"""THE JS/TS SIDE of the family measure (families.py; CLAUDE.md, "A family of implementations is reviewed as one"): the types
scripts/js-quality/family-facts.js read -- interfaces, classes and interface-typed object literals of the production JS/TS (the
`jsquality` areas: web/src/main/assets/js, infra/version-dashboard/src, the Twirl templates' inline scripts) and of their tests
(TEST_ROOTS) -- as families.TypeDef, their parents resolved by name (the one type of that name, else the one in the same file),
their methods past a limit the JS/TS report's own measures (its functions.tsv, the production files'). Pure: the facts in, the
types and each file's tokens out."""
from __future__ import annotations

import json
import os
import sys
from collections import Counter
from dataclasses import replace
from typing import Any, Dict, FrozenSet, List, Mapping, NamedTuple, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import families  # noqa: E402
import family_rows  # noqa: E402
from families import Helper, OverLimit, Token, TypeDef  # noqa: E402

TEST_ROOTS = ("infra/version-dashboard/test", "web/src/page", "page-tests-playwright")  # read for drift: a fake copying a member
FAMILY_FACTS = "scripts/js-quality/family-facts.js"
Measured = Mapping[str, Sequence[Tuple[int, str, Mapping[str, float]]]]  # file -> (line, name, {measure: value})


def measured_functions(functions_tsv: str) -> Dict[str, List[Tuple[int, str, Dict[str, float]]]]:
    """The JS/TS report's functions.tsv (`file line name area cognitive cyclomatic inner-defs lines`), by file."""
    out: Dict[str, List[Tuple[int, str, Dict[str, float]]]] = {}
    for line in functions_tsv.splitlines()[1:]:
        cells = line.split("\t")
        if len(cells) >= 8 and cells[1].isdigit():
            values = {"cognitive": float(cells[4]), "cyclomatic": float(cells[5]), "method-lines": float(cells[7])}
            out.setdefault(cells[0], []).append((int(cells[1]), cells[2], values))
    return out


def over_limit(path: str, start: int, end: int, measured: Measured, limits: Mapping[str, float]) -> Tuple[OverLimit, ...]:
    """The functions of `path` between `start` and `end` past a method limit."""
    return tuple(OverLimit(name, line, f"{kind} {value:g}") for line, name, values in measured.get(path, ())
                 if start <= line <= end for kind, value in values.items() if value > limits[kind])


def type_of(path: str, fact: Mapping[str, Any], production: bool, measured: Measured, limits: Mapping[str, float]) -> TypeDef:
    start, end, name = int(fact["start"]), int(fact["end"]), str(fact["name"])
    helpers = tuple(Helper(str(h["name"]), int(h["line"]), int(h["end"]), tuple(str(t) for t in h["tokens"])) for h in fact["helpers"])
    return TypeDef(
        id=f"{path}:{name or start}", name=name, path=path, start=start, end=end, abstract=bool(fact["abstract"]),
        production=production, abstract_members=int(fact["abstractMembers"]), declared=frozenset(str(d) for d in fact["declared"]),
        helpers=helpers, over_limit=() if fact["abstract"] else over_limit(path, start, end, measured, limits), defs=int(fact["defs"]),
        logic_lines=tuple(int(n) for n in fact["logicLines"]), written=tuple(str(w) for w in fact["written"]))


def unique_ids(types: List[TypeDef]) -> List[TypeDef]:
    """Two types of one name in one file keep apart: the second and later keyed `#2`, `#3`..."""
    seen: Counter[str] = Counter()
    out: List[TypeDef] = []
    for t in types:
        seen[t.id] += 1
        out.append(t if seen[t.id] == 1 else replace(t, id=f"{t.id}#{seen[t.id]}"))
    return out


def types_of(read: Mapping[str, Mapping[str, Any]], production: FrozenSet[str], measured: Measured,
             limits: Mapping[str, float]) -> Tuple[List[TypeDef], Dict[str, List[Token]]]:
    """The types family-facts.js read (`file -> {types, tokens}`), resolved, and each file's tokens."""
    raw = unique_ids([type_of(path, fact, path in production, measured, limits)
                      for path, facts in sorted(read.items()) for fact in facts["types"]])
    wraps = {(path, int(fact["start"])): [str(w) for w in fact["wraps"]] for path, facts in read.items() for fact in facts["types"]}
    resolve = families.resolver(raw)
    nothing: FrozenSet[str] = frozenset()
    resolved = [replace(t, parents=tuple(p for p in (resolve(w, t.path, nothing) for w in t.written) if p and p != t.id),
                                 wrapped=tuple(p for p in (resolve(w, t.path, nothing) for w in wraps.get((t.path, t.start), [])) if p))
                for t in raw]
    tokens = {path: [(str(t[0]), int(t[1])) for t in facts["tokens"]] for path, facts in read.items()}
    return resolved, tokens


def production_files(modules_json: str) -> List[str]:
    """The files a measured pass read (the JS/TS report's modules.json)."""
    modules: List[Mapping[str, Any]] = json.loads(modules_json)
    return [str(m["path"]) for m in modules]


def test_sources(listing: str) -> List[str]:
    """The JS/TS sources of a `git ls-files` listing of TEST_ROOTS (declarations and dependencies left out)."""
    return [p for p in listing.split("\n") if p.endswith(family_rows.JS_EXTENSIONS) and "node_modules/" not in p
            and not p.endswith(".d.ts")]


class Facts(NamedTuple):
    """What a measured pass's families are read from: family-facts.js's output, the production files, the functions.tsv."""
    read: Mapping[str, Mapping[str, Any]]
    production: FrozenSet[str]
    functions: str


def measured(facts: Facts, table: Mapping[str, float], kept: str) -> Tuple[List[families.Health], str]:
    """A pass's families and the over-limit rows they add (TSV lines; a family kept on purpose, in `kept`, left to its table)."""
    limits = {kind: table[kind] for kind in ("cognitive", "cyclomatic", "method-lines")}
    types, tokens = types_of(facts.read, facts.production, measured_functions(facts.functions), limits)
    healths = families.measure(types, tokens)
    rows = family_rows.left_to_table(family_rows.rows(healths, families.limits_of(table)), kept)
    return healths, "".join(f"{kind}\t{key}\t{value:g}\n" for kind, key, value in rows)
