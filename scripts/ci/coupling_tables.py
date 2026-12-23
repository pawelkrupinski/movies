#!/usr/bin/env python3
# Purpose: The movies-only checks over the coupling tables (data registries never exempt, every package placed, the baseline's row shape)
"""The movies-only checks over the coupling tables the shared ratchets library's measure reads but does not judge (they lived in
CouplingSpec until the JVM measures moved onto the library, shr-J4b deleted it): exit 1 names every problem, 0 is clean.

  1. REGISTRIES HOLDING ONLY DATA ARE NEVER EXEMPT: `models.City`, `models.Country` and `services.cinemas.pl.PolishVenueRegistry`
     are tables of values, so no fan-out row (root, registry, config, class) may cover them: their fan-out counts a collaborator
     past the limit like any class (a `registry` row's data exemption is for the venue rosters and scraper catalogues).
  2. THE LAYER TABLE PLACES EVERY PACKAGE: every package a production source file declares is measured as the library measures
     it (its top two segments, a deeper one with a row of its own), has a `layer` row, and a package of an ordered layer (one with
     `rank` rows) has a `rank` row; the table's rows are of the shape the library's Layers.parse accepts and every ordering
     fact CLAUDE.md names holds (tools lowest, models, settings, the application, the web tier, the composition roots top).
  3. THE COUPLING BASELINE'S ROW SHAPE: its header, three columns a row, a whole-number value, one row a key, only known kinds,
     every frozen distance row with its ceiling at most 0.02 above it, and its `limit` rows the library's constants.
  4. A KEY IS FROZEN OR EXEMPTED, NEVER BOTH (the library's v0.34.0 rule; no library gate reads this pair): no `kind key` of the
     coupling baseline is also a row of the quality exceptions, which keep the coupling kinds held there (ce, module-edge,
     databag, datafanout, logic-fanout, collaborator-distance). The coupling ratchet would only see such a key as an unrecorded
     fall; this names it.

Run: python3 scripts/ci/coupling_tables.py [<repository root>]; the self-test: coupling_tables_test.py"""
from __future__ import annotations

import itertools
import os
import re
import sys
from typing import Dict, List, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
from coupling_exemption_table import FAN_OUT_KINDS  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from coupling_rows import DISTANCE_CAP, QUALITY_EXCEPTIONS, layer_of, layer_units, package_of, parse_layers  # noqa: E402
from ratchets import overlap  # noqa: E402  (the shared library's, on the path since coupling_rows)

EXEMPTIONS_PATH = "test/resources/coupling-exemptions.tsv"
LAYERS_PATH = "test/resources/coupling-layers.tsv"
BASELINE_PATH = "test/resources/coupling-baseline.tsv"
COUPLING_SOURCE = "vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/Coupling.scala"
DATA_COUPLING_SOURCE = "vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/DataCoupling.scala"
BASELINE_SOURCE = "vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/CouplingBaseline.scala"  # BaselineHeader (library v0.30.0)
TABLE_KEYS = ("coupling", "data", "header", "layers", "exemptions", "baseline", "kept")
SOURCE_MODULES = ("geodata", "base", "http", "common", "identity", "scrapers", "worker", "web")

TABLE_PATHS = (COUPLING_SOURCE, DATA_COUPLING_SOURCE, BASELINE_SOURCE, LAYERS_PATH, EXEMPTIONS_PATH, BASELINE_PATH, QUALITY_EXCEPTIONS)  # TABLE_KEYS, in order
DATA_REGISTRIES = ("models.City", "models.Country", "services.cinemas.pl.PolishVenueRegistry")
# The layers every package's place is held to, bottom up: a representative package of each (the table's own 2026-11 order).
EXPECTED_LAYERS = (("tools", 0), ("models", 1), ("settings", 2), ("services.identity", 3), ("clients", 3), ("controllers", 4),
                   ("modules.wiring", 5))
ORDERED_LAYERS = (3, 5)
KNOWN_KINDS = {"limit", "module-edge", "cycle-edge", "ce", "fanout", "distance", DISTANCE_CAP, "datafanout", "databag",
               "logic-fanout", "collaborator-distance", "layer-violation", "rank-violation"}
MIN_SOURCES = 500
MAX_CEILING_ABOVE_DISTANCE = 2  # hundredths (coupling_rows.py's THE CEILING)
LIMIT_CONSTANTS = {  # the baseline's `limit` row -> the library's constant it must equal
    "fanout": (COUPLING_SOURCE, "DefaultFanOutLimit"), "fanout-measure": (COUPLING_SOURCE, "FanOutMeasure"),
    "new-package-ce": (COUPLING_SOURCE, "DefaultNewPackageCeLimit"), "distance": (COUPLING_SOURCE, "DefaultDistanceLimit"),
    "distance-min-types": (COUPLING_SOURCE, "DefaultDistanceMinTypes"), "distance-measure": (COUPLING_SOURCE, "PackageMeasure"),
    "logic-fanout": (DATA_COUPLING_SOURCE, "LogicFanOutLimit"), "datafanout": (DATA_COUPLING_SOURCE, "DataFanOutLimit"),
    "databag": (DATA_COUPLING_SOURCE, "DataBagLimit"), "collaborator-distance": (DATA_COUPLING_SOURCE, "CollaboratorDistanceLimit"),
    "data-measure": (DATA_COUPLING_SOURCE, "DataMeasure")}


def rows_of(text: str) -> List[List[str]]:
    return [line.split("\t") for line in text.splitlines() if line.strip() and not line.startswith("#")]


def pattern_matches(pattern: str, name: str) -> bool:
    """The exemption table's pattern: `*` any run of characters (dots too), `p.*` also `p` itself."""
    if pattern.endswith(".*") and name == pattern[:-2]:
        return True
    return re.fullmatch(".*".join(re.escape(part) for part in pattern.split("*")), name) is not None


def exempt_registries(exemptions_text: str) -> List[str]:
    """The data registries a fan-out row of the table covers: each `kind pattern` naming one, empty when none does."""
    return [f"{name} is covered by `{cols[0]} {cols[1]}`: a table of values counts its collaborators like any class"
            for name in DATA_REGISTRIES for cols in rows_of(exemptions_text)
            if cols[0] in FAN_OUT_KINDS and len(cols) > 1 and pattern_matches(cols[1], name)]


def _layer_or_rank_problems(cols: List[str], layers: Set[str], seen_ranks: Set[str]) -> List[str]:
    kind, why = cols[0], cols[-1].strip()
    if len(cols) != 4 or not cols[1].isdigit():
        return [f"a `{kind}` row is `{kind} <number> <package> <why>`: {cols}"]
    if not why:
        return [f"the {kind} row of {cols[2]} has no why"]
    if kind != "rank":
        return []
    if cols[2] in seen_ranks:
        return [f"{cols[2]} has two rank rows"]
    if not any(cols[2] == p or cols[2].startswith(p + ".") for p in layers):
        return [f"the rank row of {cols[2]} sits in no layer"]
    return []


def _described_row_problems(cols: List[str]) -> List[str]:
    kind = cols[0]
    if len(cols) != 3 or not cols[-1].strip():
        return [f"an `{kind}` row is `{kind} <what> <why>`, and its why is not empty: {cols}"]
    return []


def layer_table_shape(text: str) -> List[str]:
    """The rows the library's Layers.parse refuses, and the ones that would leave a package with no place."""
    problems: List[str] = []
    seen_ranks: Set[str] = set()
    rows = rows_of(text)
    layers = {cols[2] for cols in rows if cols[0] == "layer" and len(cols) > 2}
    for cols in rows:
        if cols[0] in ("layer", "rank"):
            problems += _layer_or_rank_problems(cols, layers, seen_ranks)
            if cols[0] == "rank" and len(cols) > 2:
                seen_ranks.add(cols[2])
        elif cols[0] in ("allow", "infrastructure"):
            problems += _described_row_problems(cols)
        else:
            problems.append(f"unknown row kind `{cols[0]}`: {cols}")
    return problems


def declared_packages(sources: Dict[str, str]) -> Set[str]:
    """Every package the production sources declare (their leading `package` clauses joined), as the library measures it."""
    declared: Set[str] = set()
    for text in sources.values():
        chain: List[str] = []
        for line in text.splitlines():
            clause = re.match(r"package\s+([\w.]+)\s*$", line)
            if clause:
                chain.append(clause.group(1))
            elif chain and line.strip() and not line.startswith("//"):
                break
        if chain:
            declared.add(".".join(chain))
    return declared


def _unplaced_problems(rows: Dict[str, int], ranks: Dict[str, int], units: Set[str], sources: Dict[str, str]) -> List[str]:
    ordered = {layer_of(rows, package) for package in ranks}
    measured = sorted({package_of(full + ".X", units) for full in declared_packages(sources)})
    return [problem for package in measured for problem in _placement_problems(package, layer_of(rows, package), ordered, ranks)]


def _placement_problems(package: str, layer: Optional[int], ordered: Set[Optional[int]], ranks: Dict[str, int]) -> List[str]:
    """A package with no layer row is only that: `ordered` may hold None (a rank row in no layer), never a layer of it."""
    if layer is None:
        return [f"package {package} has no layer row"]
    if layer in ordered and package not in ranks:
        return [f"package {package} sits in the ordered layer {layer} and has no rank row"]
    return []


def _expected_layer_problems(rows: Dict[str, int], ranks: Dict[str, int]) -> List[str]:
    ordered = {layer_of(rows, package) for package in ranks}
    return ([f"{package} should sit in layer {expected}, not {layer_of(rows, package)}"
             for package, expected in EXPECTED_LAYERS if layer_of(rows, package) != expected]
            + ([] if set(ORDERED_LAYERS) <= ordered
               else [f"layers {ORDERED_LAYERS} must be ordered (hold rank rows), the table's are {sorted(x for x in ordered if x is not None)}"]))


def layer_table_places(text: str, sources: Dict[str, str]) -> List[str]:
    """Every declared package placed in a layer and, in an ordered layer, ranked; the table's order the way CLAUDE.md names it."""
    rows, _, ranks = parse_layers(text)
    return _unplaced_problems(rows, ranks, layer_units(text), sources) + _expected_layer_problems(rows, ranks)


def library_constant(source_text: str, name: str) -> int:
    found = re.search(rf"\bval {name}\s*(?::\s*Int\s*)?=\s*(\d+)", source_text)
    if found is None:
        raise ValueError(f"no `val {name} = <number>` in the library source")
    return int(found.group(1))


def _value_problems(rows: List[List[str]]) -> List[str]:
    return ([f"the value of {cols[0]} {cols[1]} is not a whole number: {cols[2]!r}" for cols in rows if not re.fullmatch(r"[0-9]+", cols[2])]
            + [f"unknown kind {kind}" for kind in sorted({cols[0] for cols in rows} - KNOWN_KINDS)])


def _row_problems(rows: List[List[str]]) -> List[str]:
    shaped = [cols for cols in rows if len(cols) == 3]
    keys = [(cols[0], cols[1]) for cols in shaped]
    return ([f"not `kind key value`: {cols}" for cols in rows if len(cols) != 3] + _value_problems(shaped)
            + [f"two rows for {kind} {key}" for kind, key in sorted({k for k in keys if keys.count(k) > 1})])


def _valued(rows: List[List[str]], kind: str) -> Dict[str, int]:
    return {cols[1]: int(cols[2]) for cols in rows if cols[0] == kind}


def _ceiling_problems(rows: List[List[str]]) -> List[str]:
    distance, ceilings = _valued(rows, "distance"), _valued(rows, DISTANCE_CAP)
    return ([f"distance {package} has no {DISTANCE_CAP} row" for package in sorted(distance.keys() - ceilings.keys())]
            + [f"{DISTANCE_CAP} {package} has no distance row" for package in sorted(ceilings.keys() - distance.keys())]
            + [f"{DISTANCE_CAP} {package} is {ceilings[package] - d} above its distance row, at most {MAX_CEILING_ABOVE_DISTANCE} allowed"
               for package, d in sorted(distance.items()) if ceilings.get(package, d) - d > MAX_CEILING_ABOVE_DISTANCE])


def _limit_problems(rows: List[List[str]], constants: Dict[str, int]) -> List[str]:
    limits = _valued(rows, "limit")
    return ([f"limit {key} is {limits.get(key)}, the library's is {value}" for key, value in sorted(constants.items()) if limits.get(key) != value]
            + [f"limit {key} is no limit the library names" for key in sorted(limits.keys() - constants.keys())])


def baseline_shape(text: str, header: Sequence[str], constants: Dict[str, int]) -> List[str]:
    """The baseline's rows: shape, kinds, one row a key, ceilings, and the limits the library's own."""
    lines = text.splitlines()
    rows = [line.split("\t", -1) for line in lines if line.strip() and not line.startswith("#")]
    opening = [] if list(lines[:len(header)]) == list(header) else ["the baseline does not open with the library's header (bin/coupling-report --update writes it)"]
    if not rows:
        return opening + ["the baseline holds no row"]
    shaped = _row_problems(rows)
    wellformed = [cols for cols in rows if len(cols) == 3 and cols[2].isdigit()]
    return opening + shaped + _ceiling_problems(wellformed) + _limit_problems(wellformed, constants)


def library_header(baseline_source: str) -> List[str]:
    block = re.search(r"val BaselineHeader: Seq\[String\] = Seq\((.*?)\n  \)", baseline_source, re.S)
    if block is None:
        raise ValueError("no BaselineHeader in the library's CouplingBaseline.scala")
    return [literal.replace('\\"', '"') for literal in re.findall(r'^\s*"(.*)",?\s*$', block.group(1), re.M)]


def listing(files: Files, root: str) -> List[str]:
    """Every file below each module's production Scala tree."""
    return list(itertools.chain.from_iterable(
        map(files.under, (files.path(root, module, "src", "main", "scala") for module in SOURCE_MODULES))))


def scala_only(paths: Sequence[str]) -> List[str]:
    return [path for path in paths if path.endswith(".scala")]


def load(files: Files, root: str) -> Dict[str, object]:
    """Everything the checks judge, read once: the production sources, then the tables and the library's sources by name."""
    paths = scala_only(listing(files, root))
    named = dict(zip(TABLE_KEYS, (files.read_text(files.path(root, path)) for path in TABLE_PATHS)))
    return {"sources": dict(zip(paths, map(files.read_text, paths))), **named}


def judge(loaded: Dict[str, object]) -> Tuple[List[str], str]:
    """Every problem of what was read, and the coverage said beside the verdict."""
    sources: Dict[str, str] = loaded["sources"]  # type: ignore[assignment]
    if len(sources) < MIN_SOURCES:  # a vacuity floor: a tree this small is a wrong root, not a clean one
        raise SystemExit(f"coupling_tables: only {len(sources)} production sources: wrong root? (exit 2)")
    layers, coupling, data = str(loaded["layers"]), str(loaded["coupling"]), str(loaded["data"])
    constants = {key: library_constant(coupling if path == COUPLING_SOURCE else data, name) for key, (path, name) in LIMIT_CONSTANTS.items()}
    problems = (exempt_registries(str(loaded["exemptions"])) + layer_table_shape(layers) + layer_table_places(layers, sources)
                + baseline_shape(str(loaded["baseline"]), library_header(str(loaded["header"])), constants)
                + overlap.refusals(BASELINE_PATH, str(loaded["baseline"]), QUALITY_EXCEPTIONS, str(loaded["kept"])))
    return problems, f"{len(sources)} production sources, {len(declared_packages(sources))} packages, {len(constants)} limits"


def check(files: Files, root: str) -> Tuple[List[str], str]:
    return judge(load(files, root))


def main(argv: Sequence[str]) -> int:
    root = argv[1] if len(argv) > 1 else os.path.dirname(os.path.dirname(HERE))
    problems, coverage = check(Files.here(), root)
    for problem in problems:
        print(f"coupling_tables: {problem}")
    print(f"coupling_tables: {len(problems)} problem(s); scanned {coverage}")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
