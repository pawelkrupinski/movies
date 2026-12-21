#!/usr/bin/env python3
# script-test-width: 2 (its JS leg runs family-facts.js under node)
"""The JS/TS family measure (scripts/lib/family_measure: families.py, js_families.py; scripts/js-quality/family-facts.js;
CLAUDE.md, "A family of implementations is reviewed as one"): a CLEAN family (distinct members) scores low and
is no row, a MESSY one (a logic helper copied across members, a fake copying it) scores high with its smell rows; the negative
pairs -- a canned-answer stub is no smell while a fake copying the real logic is drift, a shared constructor header is no clone
while a shared branch is. The Python half is the shared library's (its test_family_structural.py).
Run: python3 scripts/lib/family_measure/families_test.py"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, List, Mapping, Sequence

LIB = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ROOT = os.path.dirname(os.path.dirname(LIB))
sys.path[:0] = [LIB]  # the measure
from family_measure import families, family_rows, js_families  # noqa: E402

LIMITS = {"cognitive": 10.0, "cyclomatic": 10.0, "method-lines": 50.0}
def only(healths: List[families.Health]) -> families.Health:
    assert len(healths) == 1, [h.family.root.id for h in healths]
    return healths[0]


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
