"""The measured rows the coupling ratchet refuses (coupling_ratchet.py, its module docstring): a package cycle edge, a
layer or rank violation, a new cross-module edge kind, a Ce past its row, a frozen fan-out or distance past its row or
newly past the limit -- one sentence each."""
from __future__ import annotations

from typing import Callable, Dict, List, Optional, Tuple


from coupling_rows import EXEMPTIONS_PATH, FROZEN, QUALITY_EXCEPTIONS, Edges, Rows, limits, moved, of_kind
from ratchets import baseline_ratchet  # on the path since coupling_rows imported trailers

Renamed = Dict[Tuple[str, str], str]


def behind(edges: Edges, key: str) -> str:
    """The class references behind a package edge, the first three: what to cut."""
    refs = edges.get(key, [])
    return f": {', '.join(refs[:3])}{', ...' if len(refs) > 3 else ''}" if refs else ""


def cycle_edges(current: Rows, edges: Edges) -> List[str]:
    return [f"a package cycle edge: {key} ({refs} class references{behind(edges, key)}) -- the package graph has no "
            "cycle, and no `Coupling:` trailer excuses one: cut it (scripts/coupling-report names every edge of the cycle)"
            for key, refs in sorted(of_kind(current, "cycle-edge").items())]


def layer_violations(current: Rows, edges: Edges) -> List[str]:
    out: List[str] = []
    for key, refs in sorted(of_kind(current, "layer-violation").items()):
        a, b = key.split("->")
        if b == "?":
            out.append(f"package {a} has no layer: give it a row in test/resources/coupling-layers.tsv")
        else:
            out.append(f"a package edge into a higher layer: {key} ({refs} class references{behind(edges, key)}) -- cut it, or "
                       "allow it with its why in test/resources/coupling-layers.tsv")
    return out


def rank_violations(current: Rows, ranks: Dict[str, int], edges: Edges) -> List[str]:
    def at(p: str) -> str:
        return f" (rank {ranks[p]})" if p in ranks else ""

    out: List[str] = []
    for key, refs in sorted(of_kind(current, "rank-violation").items()):
        a, b = key.split("->")
        if b == "?":
            out.append(f"package {a} has no rank in its layer: give it a `rank` row in test/resources/coupling-layers.tsv")
        else:
            out.append(f"an upward edge inside a layer: {a}{at(a)} -> {b}{at(b)} ({refs} class references{behind(edges, key)}) -- "
                       f"the allowed direction is {b} -> {a}: cut it (move the type down, or a trait into {a}), or re-rank with "
                       "its why in test/resources/coupling-layers.tsv")
    return out


def module_edges(current: Rows, baseline: Rows) -> List[str]:
    known = of_kind(baseline, "module-edge")
    return [f"a new cross-module edge kind: {key} ({refs} class references)"
            for key, refs in sorted(of_kind(current, "module-edge").items()) if key not in known]


def ce_rows(current: Rows, baseline: Rows) -> List[str]:
    out: List[str] = []
    allowed = limits(baseline)["new-package-ce"]
    for key, ce, was in baseline_ratchet.past_rows(of_kind(baseline, "ce"), of_kind(current, "ce"), allowed, lambda *_: False):
        out.append(f"package {key}: Ce {ce} past " + (f"its baseline {was}" if was is not None else f"the new-package limit {allowed}"))
    return out


def admits(kind: str) -> str:
    """What may admit a row newly past its limit: an exemption row for a fan-out or a distance; a dated `databag` row of
    the quality exceptions for a data type whose width is its job (a registry, a wire codec); for a class's data types
    a dated `datafanout` row likewise, when the width is its job."""
    if kind == "datafanout":
        return (f"split the type or hand its shapes on as one value; one whose width is its job (a registry, a composition root)"
                f" is a dated `datafanout <class>` row of {QUALITY_EXCEPTIONS} (`Coupling: <why>`), never --update")
    if kind == "logic-fanout":
        return (f"cut a collaborator (a pass-through, a duplicate folded into its home); one whose width is its role (a composition"
                f" root, a registry, a class with a fan-out exemption) is a dated `logic-fanout <class>` row of {QUALITY_EXCEPTIONS}"
                f" (`Coupling: <why>`), never --update")
    if kind == "collaborator-distance":
        return (f"balance the package's abstract and concrete collaborators; one whose balance is right is a dated"
                f" `collaborator-distance <package>` row of {QUALITY_EXCEPTIONS} (`Coupling: <why>`), never --update")
    if kind == "databag":
        return (f"split the type or hand its shapes on as one value; one whose width is its job (a registry, a wire codec)"
                f" is a dated `databag <type>` row of {QUALITY_EXCEPTIONS} (`Coupling: <why>`), never --update")
    return f"only an exemption row admits it ({EXEMPTIONS_PATH}, with `Coupling: <why>`), never --update"


def frozen_kind_rows(kind: str, noun: str, what: str, current: Rows, baseline: Rows, renamed: Renamed) -> List[str]:
    out: List[str] = []
    limit = limits(baseline)[kind]
    base, cur = of_kind(baseline, kind), of_kind(current, kind)
    def credited(key: str, value: int) -> bool:
        return (kind, key) in renamed or moved(key, value, base, cur)

    for key, value, was in baseline_ratchet.past_rows(base, cur, baseline_ratchet.ANY_NEW, credited):  # a row exists only past the limit
        out.append(f"{noun} {key}: {what} {value} past its frozen row {was} -- a frozen row only falls" if was is not None
                   else f"{noun} {key}: {what} {value} past the limit {limit} -- cut it below the limit; " + admits(kind))
    return out


def frozen_rows(current: Rows, baseline: Rows, renamed: Renamed) -> List[str]:
    return [line for kind, noun, what in FROZEN for line in frozen_kind_rows(kind, noun, what, current, baseline, renamed)]


def violations(current: Rows, baseline: Rows, ranks: Optional[Dict[str, int]] = None, edges: Optional[Edges] = None,
               renamed: Optional[Renamed] = None) -> List[str]:
    """The measured rows the ratchet refuses -- a package cycle edge, a layer or rank violation, a row past the
    baseline -- one sentence each. `renamed`: the (kind, key) rows a range's renames carry over (`rename_credit`)."""
    ranks, edges, renamed = ranks or {}, edges or {}, renamed or {}
    parts: List[Callable[[], List[str]]] = [
        lambda: cycle_edges(current, edges),
        lambda: layer_violations(current, edges),
        lambda: rank_violations(current, ranks, edges),
        lambda: module_edges(current, baseline),
        lambda: ce_rows(current, baseline),
        lambda: frozen_rows(current, baseline, renamed),
    ]
    return [line for part in parts for line in part()]
