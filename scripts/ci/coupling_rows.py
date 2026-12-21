"""The coupling ratchet's rows (coupling_ratchet.py, its module docstring): the `kind<TAB>key<TAB>value` rows the
couplingReport measures and the baseline holds, their limits, the layer table, the frozen kinds and how they are
measured, the reference sets, and the baseline `update` writes (each frozen distance row followed by its ceiling)."""
from __future__ import annotations

from typing import AbstractSet, Dict, List, Mapping, Optional, Set, Tuple, TypeVar

import trailers
from ratchets import baseline_ratchet
import ci_machine
from ratchets import reasons  # the shared library's, on the path since baseline_ratchet

BASELINE_PATH = "test/resources/coupling-baseline.tsv"
LAYERS_PATH = "test/resources/coupling-layers.tsv"
EXEMPTIONS_PATH = "test/resources/coupling-exemptions.tsv"
# THE QUALITY EXCEPTIONS (2026-12-16): a key past a quality limit kept on purpose in any language, a `ce` or `module-edge`
# row among them (coupling_growth.edge_refusals); quality_ratchet.py names the table for every quality ratchet
QUALITY_EXCEPTIONS = "test/resources/quality-exceptions.tsv"
# A KEPT DATA BAG (2026-12-17), DATA FAN-OUT (2026-12-19) or PACKAGE Ce (2026-12-20): a data type past the databag limit, or a class past the datafanout
# limit, on purpose -- a venue roster, a wire codec, a registry, a composition root -- is a dated `databag <type>` /
# `datafanout <class>` / `ce <package>` row of the quality exceptions, its limit the value kept, held there (coupling_ratchet.kept_verdicts) and
# never a baseline row: `update` leaves it out and the check measures without it (without_kept). Since 2026-12-21 the library's
# two other data rules are kept the same way: a `logic-fanout <class>` (a class's collaborators plus the data types holding
# logic, past its limit by its role: a composition root, a registry, a class with a fan-out exemption) and a
# `collaborator-distance <package>` (its D with A over its collaborators alone).
KEPT_KINDS = ("databag", "datafanout", "ce", "logic-fanout", "collaborator-distance")
REFS_PATH = "test/resources/coupling-fanout-refs.tsv"
DISTANCE_SPLIT_TOLERANCE = 2  # hundredths a valid split may raise the distance of a package holding X, a piece, or a use
DISTANCE_CAP = "distance-cap"  # a frozen distance row's ceiling (THE CEILING): it only falls
PRESENCE = ("module-edge", "cycle-edge")  # only the pair is held, its weight is information (a cycle edge: none at all)
PRESENT = 1  # the value `update` writes for a presence row: the pair alone, so the weights of other changes never move it
VALUED = ("ce", "fanout", "distance", "datafanout", "databag", "logic-fanout", "collaborator-distance")
FROZEN = (("fanout", "class", "fan-out"), ("distance", "package", "distance D (hundredths)"),
          ("datafanout", "class", "data fan-out"), ("databag", "type", "data references"),
          ("logic-fanout", "class", "logic fan-out"),
          ("collaborator-distance", "package", "collaborator distance D (hundredths)"))  # only an exemption admits a new fan-out or distance
CLASS_KINDS = ("fanout", "datafanout", "databag", "logic-fanout")  # the frozen kinds named by a class (the others by a package)
DEFAULT_LIMITS = {"fanout": 9, "fanout-measure": 1, "new-package-ce": 8, "distance": 20, "distance-min-types": 8,
                  "distance-measure": 1, "datafanout": 15, "databag": 9, "logic-fanout": 9, "collaborator-distance": 20}
# How a frozen kind is measured (the library's bytecode/Coupling.scala's FanOutMeasure, PackageMeasure): a baseline without the row is
# measure 1. A measurement fix raises it, re-taking the kind's rows at their true values under its `Coupling:` trailer;
# a distance re-measure keeps every ceiling (THE CEILING): it re-takes the rows, never the owner's caps.
MEASURES = ("fanout-measure", "distance-measure")
LIMIT_KEYS = {"fanout": ("fanout", "fanout-measure"), "distance": ("distance", "distance-min-types", "distance-measure"),
              "datafanout": ("datafanout",), "databag": ("databag",), "logic-fanout": ("logic-fanout",),
              "collaborator-distance": ("collaborator-distance",)}

Rows = Dict[Tuple[str, str], int]
Edges = Dict[str, List[str]]  # "<from package>-><to package>" -> its class references, "<from class> -> <to class>"
Layers = Tuple[Dict[str, int], Set[str], Dict[str, int]]
Fanouts = Tuple[Dict[str, int], Dict[str, Set[str]]]  # every class's held fan-out, and what it counts (when given)


def parse(text: str) -> Rows:
    return baseline_ratchet.parse_rows(text, int)


def limits(rows: Rows) -> Dict[str, int]:
    out = dict(DEFAULT_LIMITS)
    out.update({key: value for (kind, key), value in rows.items() if kind == "limit"})
    return out


N = TypeVar("N", int, float)  # the Scala ratchets' rows are whole numbers, the Python and JS ones' any number


def of_kind(rows: Mapping[Tuple[str, str], N], kind: str) -> Dict[str, N]:
    return {key: value for (k, key), value in rows.items() if k == kind}


def read_edges(text: str) -> Edges:
    """couplingReport's edges file: `<from package>-><to package><TAB><from class>-><to class>` a line."""
    out: Edges = {}
    for line in text.splitlines():
        if "\t" in line:
            key, ref = line.split("\t", 1)
            out.setdefault(key, []).append(ref.replace("->", " -> "))
    return out


def moved(key: str, value: int, old: Dict[str, int], new: Dict[str, int]) -> bool:
    """Whether `key` is a frozen row that moved: a row of the same simple name, at or above `value`, gone from `new` --
    and no more rows of that simple name new in `new` than gone from it: one row gone to two is no move."""
    simple = key.rsplit(".", 1)[-1]
    gone = [v for k, v in old.items() if k.rsplit(".", 1)[-1] == simple and k not in new]
    arrived = [k for k in new if k.rsplit(".", 1)[-1] == simple and k not in old]
    return any(v >= value for v in gone) and len(arrived) <= len(gone)


def parse_layers(text: str) -> Layers:
    """The layer table's `layer` rows (prefix -> layer), `allow` edges and `rank` rows (package -> rank)
    (the library's bytecode/Coupling.scala's Layers.parse is the one that judges the table's shape; this reads only what loosening
    compares and the violations cite)."""
    rows: Dict[str, int] = {}
    allowed: Set[str] = set()
    ranks: Dict[str, int] = {}
    for line in text.splitlines():
        cols = line.split("\t")
        if cols[0] == "layer" and len(cols) >= 3 and cols[1].isdigit():
            rows[cols[2]] = int(cols[1])
        elif cols[0] == "rank" and len(cols) >= 3 and cols[1].isdigit():
            ranks[cols[2]] = int(cols[1])
        elif cols[0] == "allow" and len(cols) >= 2:
            allowed.add(cols[1])
    return rows, allowed, ranks


def layer_of(rows: Dict[str, int], pkg: str) -> Optional[int]:
    """A package's layer: the longest prefix row naming it (Coupling.Layers.layerOf), None for none."""
    named = [p for p in rows if pkg == p or pkg.startswith(p + ".")]
    return rows[max(named, key=len)] if named else None


def layer_units(layers_text: str) -> Set[str]:
    """The packages of three or more segments the layer table gives a row of their own (Coupling.Layers.units): each is
    measured as a package of its own, not as part of its top two segments."""
    rows, _, ranks = parse_layers(layers_text)
    return {p for p in list(rows) + list(ranks) if p.count(".") >= 2}


def package_of(cls: str, units: AbstractSet[str] = frozenset()) -> str:
    """A class's package as the report groups it (Coupling.packageOf): the longest of `units` (the deeper packages
    measured on their own, `layer_units`) that is its full package or holds it, else the full package cut to its top two
    segments."""
    full = cls.rpartition(".")[0]
    if not full:
        return "<root>"
    held = [u for u in units if full == u or full.startswith(u + ".")]
    return max(held, key=len) if held else ".".join(full.split(".")[:2])


def recorded_refs(text: str) -> Dict[str, Set[str]]:
    """The frozen reference sets (test/resources/coupling-fanout-refs.tsv): `<class><TAB><target>` a line."""
    out: Dict[str, Set[str]] = {}
    for line in text.splitlines():
        if "\t" in line and not line.startswith("#"):
            cls, target = line.split("\t", 1)
            out.setdefault(cls, set()).add(target)
    return out


def read_fanouts(path: str) -> Optional[Fanouts]:
    """couplingReport's fanouts file: `<class><TAB><held fan-out>[<TAB><target>,<target>...]` a line, every class; None
    without one."""
    if not path:
        return None
    return parse_fanouts(ci_machine.read_text(path))


def parse_fanouts(text: str) -> Fanouts:
    """`read_fanouts`' lines as (held fan-out per class, target classes per class that names any)."""
    counts: Dict[str, int] = {}
    targets: Dict[str, Set[str]] = {}
    for cols in (line.split("\t") for line in text.splitlines() if "\t" in line):
        counts[cols[0]] = int(cols[1])
        if len(cols) > 2:
            targets[cols[0]] = set(filter(None, cols[2].split(",")))
    return counts, targets


def refrozen(old: Rows, new: Rows, kind: str) -> bool:
    """Whether the limits of a frozen kind changed between `old` and `new`: its rows are then taken again, under the new
    limit -- the change that sets a limit (a raise is growth, needing its trailer; a fall tightens) or how the kind is
    measured (a measure's absent row is measure 1)."""
    old_lim, new_lim = limits(old), limits(new)
    return any((("limit", key) not in old and key not in MEASURES) or old_lim.get(key) != new_lim.get(key)
               for key in LIMIT_KEYS[kind])


def remeasured_only(old: Rows, new: Rows, kind: str) -> bool:
    """Whether only how `kind` is measured changed between `old` and `new` (its MEASURES row), not a limit."""
    old_lim, new_lim = limits(old), limits(new)
    keys = LIMIT_KEYS[kind]
    return all(old_lim.get(k) == new_lim.get(k) for k in keys if k not in MEASURES) and refrozen(old, new, kind)


def ceilings(rows: Rows) -> Dict[str, int]:
    """Each frozen distance row's ceiling (THE CEILING): its `distance-cap` row, else the row + DISTANCE_SPLIT_TOLERANCE."""
    caps = of_kind(rows, DISTANCE_CAP)
    return {pkg: caps.get(pkg, d + DISTANCE_SPLIT_TOLERANCE) for pkg, d in of_kind(rows, "distance").items()}


def row_kind(line: str) -> str:
    """A `kind<TAB>key<TAB>value` row's kind, "" for any other line."""
    parts = line.split("\t")
    return parts[0] if len(parts) == 3 else ""


def ceiling_row(pkg: str, distance: int, caps: List[Dict[str, int]]) -> str:
    """A frozen distance row's ceiling: the least of each side's and the row + DISTANCE_SPLIT_TOLERANCE."""
    return f"{DISTANCE_CAP}\t{pkg}\t{min([c[pkg] for c in caps if pkg in c] + [distance + DISTANCE_SPLIT_TOLERANCE])}"


def held(line: str, kind: str) -> str:
    """A measured line as the baseline holds it: a presence row (PRESENCE) as its pair alone, at PRESENT."""
    return "\t".join((kind, line.split("\t")[1], str(PRESENT))) if kind in PRESENCE else line


def with_ceilings(measured_text: str, sides: List[Rows]) -> str:
    """The baseline `update` writes: the measured rows -- a presence row (PRESENCE) as its pair alone, at PRESENT: only
    the pair is held, so a count another change moved is no row to rewrite -- each frozen distance row followed by its
    ceiling, the least of each side's (`sides`: the baselines it replaces) and the row + DISTANCE_SPLIT_TOLERANCE."""
    distances = of_kind(parse(measured_text), "distance")
    caps = [ceilings(side) for side in sides]
    out: List[str] = []
    for line in measured_text.splitlines():
        kind = row_kind(line)
        if kind != DISTANCE_CAP:
            out.append(held(line, kind))
        if kind == "distance":
            pkg = line.split("\t")[1]
            out.append(ceiling_row(pkg, distances[pkg], caps))
    return "\n".join(out) + "\n"


def sides_from(text: Optional[str], staged: List[Optional[str]]) -> List[Rows]:
    """The baselines an update replaces, from the file's text (None: absent) unless it holds a conflict's markers, and
    each unmerged stage's text (None: git holds no such stage)."""
    here = [parse(text)] if text is not None and "\n<<<<<<< " not in "\n" + text else []
    return here + [parse(found) for found in staged if found is not None]


def _text_if_present(path: str) -> Optional[str]:
    return ci_machine.read_text(path) if ci_machine.exists(path) else None


def _stage_text(path: str, stage: int) -> Optional[str]:
    found = ci_machine.run(["git", "show", f":{stage}:{path}"], capture_output=True)
    return found.stdout if found.returncode == 0 else None


def sides_of(path: str) -> List[Rows]:
    """The baselines an update replaces: the file as it stands and, while git holds it unmerged (a rebase's conflict
    that agentctl's regen resolves), each stage of it -- the base, ours and theirs."""
    return sides_from(_text_if_present(path), [_stage_text(path, stage) for stage in (1, 2, 3)])


def kept_keys(table: str) -> Set[Tuple[str, str]]:
    """The keys the quality exceptions' `table` text keeps out of the baseline (KEPT_KINDS)."""
    return {k for k in reasons.table_limits(table) if k[0] in KEPT_KINDS}


def without_kept(measured: str, table: str) -> str:
    """The measured rows' text without the keys the quality exceptions' `table` text keeps (KEPT_KINDS)."""
    kept = kept_keys(table)
    return "".join(line for line in measured.splitlines(keepends=True) if tuple(line.split("\t")[:2]) not in kept)


def update(current_path: str, baseline_path: str) -> Tuple[List[Rows], Rows]:
    """Write the baseline from the measured rows, the kept data bags left out: the baselines it replaced (`sides_of`)
    and the rows it wrote."""
    measured = without_kept(ci_machine.read_text(current_path), baseline_ratchet.file_text(QUALITY_EXCEPTIONS, trailers.checkout().files) or "")
    sides = sides_of(baseline_path)
    text = with_ceilings(measured, sides)
    ci_machine.write_text(baseline_path, text)
    return sides, parse(text)


def stale_class_rows(fanouts: Optional[Fanouts], baseline: Rows) -> List[str]:
    """THE CLASS EXEMPTIONS HELD (2026-12-21: 54 of 63 `class` rows had gone stale unseen once the library's fan-out stopped
    counting the data types holding logic): each numbered `class` row of the coupling exemptions against its class's held
    fan-out (`fanouts`, couplingReport's): a class within the baseline's fan-out limit, or gone, strikes its row, one below
    its row's limit lowers it (a rise past it is the measure's own refusal). Nothing without a fan-out measure or limit."""
    limit = baseline.get(("limit", "fanout"))
    if fanouts is None or limit is None:
        return []
    held = class_limits(baseline_ratchet.file_text(EXEMPTIONS_PATH, trailers.checkout().files) or "")
    verdicts = {key: reasons.limit_verdict(row, past_limit(fanouts[0].get(key), limit)) for key, row in sorted(held.items())}
    return [f"class {key}: {verdict}" for key, verdict in verdicts.items() if verdict]


def class_limits(table: str) -> Dict[str, float]:
    """The numbered `class` rows of the coupling exemptions' `table` text: each class's limit (an `exempt` row is not judged)."""
    return {key: row for (kind, key), row in reasons.table_limits(table).items() if kind == "class" and row is not None}


def past_limit(value: Optional[int], limit: int) -> Optional[float]:
    """A fan-out as an exemption row judges it: the value past the `limit`, None within it or for a class not measured."""
    return float(value) if value is not None and value > limit else None
