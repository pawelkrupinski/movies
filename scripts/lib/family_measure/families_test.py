#!/usr/bin/env python3
# script-test-width: 2 (its JS leg runs family-facts.js under node)
"""The Python and JS/TS family measure (scripts/lib/family_measure: families.py, python_families.py, js_families.py; scripts/js-quality/family-facts.js;
CLAUDE.md, "A family of implementations is reviewed as one"): per language, a CLEAN family (distinct members) scores low and
is no row, a MESSY one (a logic helper copied across members, a fake copying it) scores high with its smell rows; the negative
pairs -- a canned-answer stub is no smell while a fake copying the real logic is drift, a shared constructor header is no clone
while a shared branch is; and how a Python Protocol is reached (named, or implemented structurally in a source that sees it).
Run: python3 scripts/lib/family_measure/families_test.py"""
from __future__ import annotations

import ast
import json
import os
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, List, Mapping, Sequence, Set

LIB = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ROOT = os.path.dirname(os.path.dirname(LIB))
sys.path[:0] = [LIB, os.path.join(ROOT, "scripts", "py-quality")]  # the measure; py-quality's tokens and function measures
import clones  # noqa: E402
from family_measure import families, family_rows, js_families, python_families  # noqa: E402
import functions  # noqa: E402

LIMITS = {"cognitive": 10.0, "cyclomatic": 10.0, "method-lines": 50.0}
PORT = '''from typing import Protocol


class Fetch(Protocol):
    def fetch(self, url: str) -> str: ...
'''
OVERLOAD = '''
    def is_overload(self, status: int, body: str) -> bool:
        if status == 429 or status == 503:
            return True
        return "rate limit" in body.lower() and len(body) < 4096 and not body.startswith("<")
'''


def member(name: str, body: str, extra: str = "", base: str = "Fetch") -> str:
    return f"\n\nclass {name}({base}):{extra}\n    def fetch(self, url: str) -> str:\n        {body}\n"


def measured(sources: Mapping[str, str], edges: Mapping[str, Set[str]]) -> List[families.Health]:
    trees: Dict[str, ast.AST] = {p: ast.parse(text) for p, text in sources.items()}
    tokens = {p: clones.tokens_of(text) for p, text in sources.items()}
    found = {p: functions.functions(t) for p, t in trees.items()}
    return python_families.measure(python_families.Sources(trees, tokens, edges, found), LIMITS)


def only(healths: List[families.Health]) -> families.Health:
    assert len(healths) == 1, [h.family.root.id for h in healths]
    return healths[0]


IMPORTS = "from lib.port import Fetch\n"
SEES = {"lib/impls.py": {"lib/port.py"}, "lib/impls_test.py": {"lib/port.py"}}
DISTINCT = ["return url", "return url.upper()", "return url[::-1] if url else ''", "return str(len(url) * 2)",
            "return url.strip() + '/' if url.endswith('x') else url"]


class PythonFamiliesTest(unittest.TestCase):
    def test_a_clean_family_of_distinct_members_scores_low_and_is_still_a_frozen_row(self) -> None:
        impls = IMPORTS + "".join(member(f"Impl{n}", body) for n, body in enumerate(DISTINCT))
        h = only(measured({"lib/port.py": PORT, "lib/impls.py": impls}, SEES))
        self.assertEqual(("lib/port.py:Fetch", 5, 0), (h.family.root.id, h.members, h.score()))
        self.assertEqual([("limit", "family", 20.0)], family_rows.rows([h], families.Limits())[:1])
        # every measured family is a row, its score alone while no smell component has a value (2026-12-15: all frozen)
        self.assertEqual([("family", "lib/port.py:Fetch", 0.0)], family_rows.rows([h], families.Limits())[6:])
        self.assertEqual([("family", "lib/port.py:Fetch", 0.0)], family_rows.held([h], families.Limits(), ""))

    def test_a_messy_family_copying_a_logic_helper_and_a_fake_copying_it_scores_high(self) -> None:
        impls = IMPORTS + "".join(member(f"Impl{n}", body, OVERLOAD) for n, body in enumerate(DISTINCT))
        fake = IMPORTS + member("FakeFetch", "return 'fake' if url else ''", OVERLOAD) + member("Canned", "return 'ok'")
        h = only(measured({"lib/port.py": PORT, "lib/impls.py": impls, "lib/impls_test.py": fake}, SEES))
        components = dict(h.components())
        self.assertEqual((7, 6, 1), (h.members, h.judged, h.scenario))  # the canned stub is scenario data, not judged
        self.assertEqual((1, 1, 2), (components["family-clones"], components["family-concepts"], components["family-drift"]))
        self.assertEqual(100, h.score())  # 3 x 2 drift + 2 x (1 + 1) = 10 smell over max(6, 10) judged
        rows = family_rows.rows([h], families.Limits())
        self.assertIn(("family", "lib/port.py:Fetch", 100.0), rows)
        self.assertIn(("family-drift", "lib/port.py:Fetch", 2.0), rows)
        self.assertIn("fix first: FakeFetch", family_rows.past_lines([h], families.Limits())[0])
        explained = family_rows.explained([h], families.Limits())
        self.assertTrue(any(line.split("\t")[2] == "drift" for line in explained))

    def test_a_canned_stub_is_no_smell_while_a_fake_copying_the_logic_is_drift(self) -> None:
        impls = IMPORTS + "".join(member(f"Impl{n}", body, OVERLOAD if n < 1 else "") for n, body in enumerate(DISTINCT))
        canned = IMPORTS + member("Canned", "return 'ok'") + member("Raising", "raise NotImplementedError")
        copying = IMPORTS + member("FakeFetch", "return url", OVERLOAD)
        clean = only(measured({"lib/port.py": PORT, "lib/impls.py": impls, "lib/impls_test.py": canned}, SEES))
        drifting = only(measured({"lib/port.py": PORT, "lib/impls.py": impls, "lib/impls_test.py": copying}, SEES))
        self.assertEqual((0, 0), (clean.score(), len(clean.drifting)))
        self.assertEqual(1, len(drifting.clones))
        self.assertEqual(2, len(drifting.drifting))  # the clone and the concept, each a fake re-implementing Impl0's
        self.assertGreater(drifting.score(), 20)

    def test_a_shared_constructor_header_is_no_clone_while_a_shared_branch_is(self) -> None:
        header = ("\n    def __init__(self, base: str, timeout: int, retries: int, agent: str) -> None:\n"
                  "        self.base = base\n        self.timeout = timeout\n        self.retries = retries\n"
                  "        self.agent = agent\n        self.opened = []\n        self.closed = []\n")
        plain = IMPORTS + "".join(member(f"Impl{n}", body, header) for n, body in enumerate(DISTINCT))
        branching = IMPORTS + "".join(member(f"Impl{n}", body, OVERLOAD) for n, body in enumerate(DISTINCT[:3]))
        self.assertEqual(0, len(only(measured({"lib/port.py": PORT, "lib/impls.py": plain}, SEES)).clones))
        # three members sharing a logic clone are measured (family-min-cloned) and past the limit
        h = only(measured({"lib/port.py": PORT, "lib/impls.py": branching}, SEES))
        self.assertTrue(families.measured(h, families.Limits()))
        self.assertEqual(1, len(h.clones))

    def test_a_protocol_is_reached_by_name_or_structurally_only_where_its_source_is_seen(self) -> None:
        unnamed = IMPORTS + "".join(member(f"Impl{n}", body, base="object") for n, body in enumerate(DISTINCT))
        seen = only(measured({"lib/port.py": PORT, "lib/impls.py": unnamed}, SEES))
        unseen = only(measured({"lib/port.py": PORT, "lib/impls.py": unnamed}, {}))
        self.assertEqual((5, 0), (seen.members, unseen.members))

    def test_an_abc_s_abstract_methods_make_it_a_root_and_a_sub_abstraction_folds_into_it(self) -> None:
        abc = ("from abc import ABC, abstractmethod\n\n\nclass Store(ABC):\n    @abstractmethod\n"
               "    def get(self, key: str) -> str: ...\n\n\nclass Cached(Store, ABC):\n    @abstractmethod\n"
               "    def drop(self) -> None: ...\n")
        impls = "".join(f"\n\nclass S{n}(Cached):\n    def get(self, key: str) -> str:\n        return key * {n}\n"
                        "    def drop(self) -> None:\n        pass\n" for n in range(5))
        h = only(measured({"lib/store.py": abc + impls}, {}))
        self.assertEqual(("lib/store.py:Store", ["lib/store.py:Cached"], 5),
                         (h.family.root.id, [b.id for b in h.family.bases], h.members))

    def test_a_kept_family_s_rows_are_left_to_its_table(self) -> None:
        table = "family\tlib/port.py:Fetch\t2026-12-15\tport kept: its five members copy one overload classifier on purpose\t100\n"
        rows = [("limit", "family", 20.0), ("family", "lib/port.py:Fetch", 100.0), ("family-clones", "lib/port.py:Fetch", 1.0),
                ("family", "lib/other.py:Other", 30.0)]
        self.assertEqual([("limit", "family", 20.0), ("family", "lib/other.py:Other", 30.0)], family_rows.left_to_table(rows, table))
        self.assertEqual(("py", "js"), (family_rows.language_of("lib/port.py:Fetch"), family_rows.language_of("src/a.ts:Api")))


def fact(name: str, start: int, end: int, written: Sequence[str], helper_tokens: Sequence[str], logic: Sequence[int],
         abstract: bool = False) -> Dict[str, object]:
    helpers = [{"name": "isOverload", "line": start + 1, "end": end - 1, "tokens": helper_tokens}] if helper_tokens else []
    return {"name": name, "start": start, "end": end, "abstract": abstract, "written": written, "wraps": [],
            "abstractMembers": 1 if abstract else 0, "declared": ["fetch"], "helpers": helpers, "defs": 1 + len(helpers),
            "logicLines": logic}


class JsFamiliesTest(unittest.TestCase):
    """js_families over the facts' shape family-facts.js writes: the resolution, the production flag and the over-limit join."""

    def test_members_resolve_by_name_and_a_test_member_copying_logic_is_drift(self) -> None:
        body = ("if ( status === 429 || status === 503 ) { return true ; } if ( body . length > 4096 ) { return false ; } "
                "return body . toLowerCase ( ) . includes ( 'rate limit' ) && ! body . startsWith ( '<' ) ;").split()
        lines = [(t, 3) for t in body]
        read = {"src/port.ts": {"types": [fact("Fetch", 1, 3, [], [], [], abstract=True)], "tokens": []},
                "src/impls.ts": {"types": [fact(f"Impl{n}", 10 * n + 1, 10 * n + 9, ["Fetch"], body, [10 * n + 3]) for n in range(5)],
                                 "tokens": [(t, 10 * n + 3) for n in range(5) for t, _ in lines]},
                "test/fakes.ts": {"types": [fact("FakeFetch", 1, 9, ["Fetch"], body, [3])], "tokens": lines}}
        types, tokens = js_families.types_of(read, frozenset({"src/port.ts", "src/impls.ts"}),
                                             {"src/impls.ts": [(3, "Impl0.isOverload", {"cognitive": 12.0, "cyclomatic": 3.0, "method-lines": 4.0})]},
                                             LIMITS)
        h = only(families.measure(types, tokens))
        self.assertEqual(("src/port.ts:Fetch", 6), (h.family.root.id, h.members))
        self.assertEqual((1, 1, 2, 1), (len(h.clones), len(h.concepts), len(h.drifting), len(h.over_limit)))
        self.assertGreater(h.score(), 20)


def tools_modules() -> str:
    """The pinned JS tools' node_modules ("" when not installed: the leg is skipped, as js_quality_report_test's is)."""
    try:
        found = subprocess.run([os.path.join(ROOT, "scripts", "js-quality-report"), "--tools-dir"], capture_output=True, text=True)
    except OSError:
        return ""
    modules = os.path.join(found.stdout.strip(), "node_modules")
    return modules if found.returncode == 0 and os.path.isdir(os.path.join(modules, "espree")) else ""


TS_PORT = "export interface Fetch {\n  fetch(url: string): string;\n}\nexport interface Shape {\n  width: number;\n}\n"
TS_OVERLOAD = ("  isOverload(status: number, body: string): boolean {\n    if (status === 429 || status === 503) {\n"
               "      return true;\n    }\n    return body.toLowerCase().includes('rate limit') && body.length < 4096 && !body.startsWith('<');\n  }\n")


@unittest.skipUnless(tools_modules(), "the pinned JS tools are not installed here")
class FamilyFactsTest(unittest.TestCase):
    """family-facts.js over TS fixtures: implementations by `implements`, an interface-typed object literal, the logic lines."""

    def facts(self, sources: Mapping[str, str]) -> List[families.Health]:
        with tempfile.TemporaryDirectory() as root:
            for relative, text in sources.items():
                os.makedirs(os.path.dirname(os.path.join(root, relative)), exist_ok=True)
                with open(os.path.join(root, relative), "w") as f:
                    f.write(text)
            out = os.path.join(root, "facts.json")
            env = {**os.environ, "NODE_PATH": tools_modules()}
            subprocess.run(["node", os.path.join(ROOT, js_families.FAMILY_FACTS), "--root", root, "--out", out, *sources],
                           env=env, check=True)
            with open(out) as f:
                read = json.load(f)
        types, tokens = js_families.types_of(read, frozenset(p for p in sources if p.startswith("src/")), {}, LIMITS)
        return families.measure(types, tokens)

    def classes(self, overload: str) -> str:
        bodies = ["url", "url.toUpperCase()", "url ? url : ''", "String(url.length * 2)", "url.trim()"]
        return "import { Fetch } from './port';\n" + "".join(
            f"export class Impl{n} implements Fetch {{\n  fetch(url: string): string {{\n    return {b};\n  }}\n{overload}}}\n"
            for n, b in enumerate(bodies))

    def test_a_clean_ts_family_scores_low_and_a_messy_one_high(self) -> None:
        literal = "import { Fetch } from '../src/port';\nexport const canned: Fetch = { fetch: (url: string) => 'ok' };\n"
        clean = only(self.facts({"src/port.ts": TS_PORT, "src/impls.ts": self.classes(""), "test/canned.ts": literal}))
        self.assertEqual((6, 5, 0), (clean.members, clean.judged, clean.score()))  # the typed literal a member, scenario data
        fake = ("import { Fetch } from '../src/port';\nexport class FakeFetch implements Fetch {\n"
                "  fetch(url: string): string {\n    return url ? 'fake' : '';\n  }\n" + TS_OVERLOAD + "}\n")
        messy = only(self.facts({"src/port.ts": TS_PORT, "src/impls.ts": self.classes(TS_OVERLOAD), "test/fakes.ts": fake}))
        self.assertEqual((1, 1, 2), (len(messy.clones), len(messy.concepts), len(messy.drifting)))
        self.assertEqual(100, messy.score())


if __name__ == "__main__":
    unittest.main()
