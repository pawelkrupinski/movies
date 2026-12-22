#!/usr/bin/env python3
# Purpose: The ratchet diff: every frozen row that changed between two refs, before and after
# THE RATCHET DIFF (scripts/ratchet-diff; CLAUDE.md, "Code quality ratchets" and the coupling ratchet): every frozen row
# that changed between two refs, as a before -> after table, so a lane's report pastes computed numbers, never narrated
# ones. Read from the committed baselines at each ref (cheap), or, with --measure, the head side from fresh measures
# of the working tree (an agent may have skipped --update on a fall).
#
#   ratchet_diff.py --base A [--head B] [--<family>-rows F ...] [--tsv]
#       A, B: refs (B defaults to HEAD). --<family>-rows: one flag for each family a measure writes rows for (quality,
#       coupling, js, swift, kotlin, nix, terraform, twirl, sync: scripts/ci/ratchet_specs.py's registry): the head side
#       from those measured rows (ratchets.quality.QualityReport's rows.tsv, couplingReport's rows.tsv, js-quality-report's
#       over-limit.tsv, the mobile and config reports' <language>-over-limit.tsv) instead of B's baselines -- what
#       --measure passes.
#
# THE METRICS ARE THE REGISTRY'S (scripts/ci/ratchet_specs.py, one `Family` per baseline file: its kinds, how its rows print
# and follow a move): a ratchet registered there shows here without a line of this file changing. Today: cognitive, cyclomatic, inner-defs (complexity-baseline.tsv); method-lines, file-lines (length-baseline.tsv);
# copies (duplication-baseline.tsv); mixed (scala-mixed-baseline.tsv); fanout, distance, cycle-edge (coupling-baseline.tsv); the JS/TS ratchet's, each
# printed `js <kind>` (js-quality-baseline.tsv, the library's ratchets.js_quality: no move credit); the Swift and Kotlin
# ratchets', `swift <kind>` / `kotlin <kind>` ({swift,kotlin}-quality-baseline.tsv, the library's ratchets.file_quality);
# the Nix, Terraform and Twirl-markup ratchets', `nix <kind>` ... ({nix,terraform,twirl}-quality-baseline.tsv, the library's ratchets.file_quality);
# the Python ratchets', `py <kind>` (py-quality-baseline.tsv, the library's ratchets.py_quality) and `types <kind>` (py-types-baseline.tsv, ratchets.py_types:
# `types pyright` the annotation debt, `types pyright-other` limit 0 and no row, no trailer admits one; read from the committed baselines only);
# the no-synchronized ratchet's `sync sync-use` / `sync lock-use` (synchronized-baseline.tsv, scripts/ci/nosync_report.py: limit 0; no trailer for the first, `Design:` for the second);
# and the shell migration gate's shell-* rows (shell-baseline.tsv, scripts/design-rules/shell_gate.py). Each changed row is marked
#   fell      its value fell
#   rose      its value rose (or it moved and rose)
#   new       a newly frozen piece (a row past the limit that the base did not have)
#   measured  a new quality row whose every source the range left unchanged: the code was already like this, and a
#             change to the measure (2026-11-21: member vals and given aliases) or a limit is what froze it
#   removed   gone from the baseline: within the limit now (or its code gone)
#   kept as exception (<table>)  gone from the baseline into a dated row of an exception table (ratchets.tsv's `table` rows)
#   moved     re-keyed with the same value or lower (a renamed source: git -M; a moved class: the same simple name) --
#             the ratchets' own move rules (baseline_ratchet.moved_key, coupling_ratchet.moved)
# then, per metric, the rows and the summed value before -> after and how many rows are still over the limit at head.
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from typing import Any, Callable, Dict, List, Mapping, Optional, Set, Tuple

# Its sibling ratchets' bytecode stays out of the checkout: under `python3 -I` (its test's run) PYTHONDONTWRITEBYTECODE
# is ignored, and their __pycache__ landed in scripts/ci (Order independence #105).
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
import coupling_ratchet  # noqa: E402
import quality_gates  # noqa: E402  (the library's JS/TS gate as the registry configures it)
import ratchet_specs  # noqa: E402
import tool_git  # noqa: E402
from coupling_rows import parse as scala_rows  # noqa: E402  (the Scala ratchets' integer rows)

# metric -> (baseline file, ratchet family): the registry's (scripts/ci/ratchet_specs.py), in the order the tables print
METRICS: List[Tuple[str, str, str]] = ratchet_specs.metrics()
SCALA = tuple(f.name for f in ratchet_specs.FAMILIES if f.scala)  # integer rows (scala_rows); the others' are the engine's (baseline_ratchet)

Row = Tuple[str, str, Optional[float], Optional[float], str]  # metric, key, before, after, mark
Total = Tuple[str, int, int, float, float, int, int, float, Dict[str, int]]  # label, rows and sum before and after, over the limit before and after, limit, marks


def renames_in(fields: List[str]) -> Dict[str, str]:
    """The sources `git diff -M --name-status -z` follows to their new paths: R and C entries carry two paths, the rest one."""
    out, i = {}, 0
    while i < len(fields) - 1:
        status = fields[i]
        if status.startswith(("R", "C")):
            if status.startswith("R"):
                out[fields[i + 1]] = fields[i + 2]
            i += 3
        else:
            i += 2
    return out


def renames(base: str, head: Optional[str]) -> Dict[str, str]:
    """The sources git's rename detection follows from `base` to `head` (the working tree when None)."""
    return renames_in(tool_git.Git.here().text("diff", "-M", "--name-status", "-z", base, *([head] if head else [])).split("\0"))


class RefRenames:
    """baseline_ratchet.Follows' shape (follow(path) -> the path at head) over one diff between two refs."""

    def __init__(self, moves: Dict[str, str]):
        self.moves = moves

    def follow(self, path: str) -> str:
        return self.moves.get(path, path)


def untouched_paths(changed_listing: str, tree_listing: str) -> Set[str]:
    """The paths of a `ls-tree -r --name-only -z` listing that a `diff --name-only -z` listing does not name."""
    changed = set(changed_listing.split("\0"))
    return {p for p in tree_listing.split("\0") if p and p not in changed}


class Untouched:
    """The sources that exist at `base` and that the range from it to `head` (the working tree when None) never changed."""

    def __init__(self, paths: Set[str]):
        self.paths = paths

    @classmethod
    def of(cls, base: str, head: Optional[str]) -> "Untouched":
        git = tool_git.Git.here()
        return cls(untouched_paths(git.text("diff", "--name-only", "-z", base, *([head] if head else [])),
                                   git.text("ls-tree", "-r", "--name-only", "-z", base)))

    def holds(self, key: str) -> bool:
        """Whether every source of a quality key (`<path>:<Owner.method>`, `<path>`, `<path>|<path>...`) is untouched."""
        return all(p in self.paths for p in key.partition(":")[0].split("|"))


KEPT = "kept as exception"  # the mark's start; the table's file name follows in brackets
MARKS = ("fell", "rose", "new", "measured", "removed (within the limit)", KEPT, "moved")


# the coupling exemptions name WHO is exempt (a class, a root, a registry, a package), not the baseline kind it exempts
EXEMPTED_KIND = {"class": "fanout", "root": "fanout", "registry": "fanout", "config": "fanout", "foundation": "fanout", "package": "distance"}


def exception_tables() -> Tuple[Any, ...]:
    """The exception tables, as the registry (ratchets.tsv's `table` rows) lists them: path and the kinds a row may hold."""
    return tuple(trailers.checkout().registry.tables)


def table_texts(ref: Optional[str], tables: Tuple[Any, ...]) -> Dict[str, str]:
    """{path: text} of every exception table at `ref` (HEAD when none)."""
    return {table.path: trailers.text_at(ref or "HEAD", table.path) for table in tables}


def held_rows(tables: Tuple[Any, ...], texts: Mapping[str, str]) -> Dict[Tuple[str, str], str]:
    """{(baseline kind, key): the exception table's file name} of every dated row of a kind its table holds."""
    held: Dict[Tuple[str, str], str] = {}
    for table in tables:
        for line in texts[table.path].splitlines():
            cols = line.split("\t")
            if not line.startswith("#") and len(cols) > 1 and cols[0] in table.kinds:
                held.setdefault((EXEMPTED_KIND.get(cols[0], cols[0]), cols[1]), os.path.basename(table.path))
    return held


def kept_marks(rows: List[Row], held: Mapping[Tuple[str, str], str]) -> List[Row]:
    """Rows gone from a baseline marked `kept as exception (<table>)` where an exception table holds their kind and key now."""
    def marked(row: Row) -> Row:
        metric, key, before, after, mark = row
        table = held.get((metric.rpartition(" ")[2], key))
        return (metric, key, before, after, f"{KEPT} ({table})") if table and mark.startswith("removed") else row
    return [marked(row) for row in rows]


def limit_of(rows: Any, metric: str, family: str) -> int:
    """The limit of one family's kind: 0 where the family says so, else its baseline's own `limit` row -- never another
    family's (the design and coupling baselines both hold `fanout`, `distance`, `databag` and `datafanout`)."""
    if metric in ratchet_specs.family_named(family).zero_limit:
        return 0
    return coupling_ratchet.of_kind(rows, "limit").get(metric, 0)


def _moved_from(metric: str, family: str, key: str, gone: Dict[str, float], moves: RefRenames) -> Optional[str]:
    """The removed key a new `key` is the move of: a renamed source's quality row, a fan-out class of the same simple
    name; none for any other row."""
    if ratchet_specs.family_named(family).path_keyed:
        return next((old for old in sorted(gone) if baseline_ratchet.moved_key(old, moves) == key), None)
    if family == "coupling" and metric == "fanout":
        simple = key.rsplit(".", 1)[-1]
        return next((old for old in sorted(gone) if old.rsplit(".", 1)[-1] == simple), None)
    return None


def _added_row(metric: str, family: str, key: str, value: float, gone: Dict[str, float], moves: RefRenames,
               untouched: Optional[Untouched]) -> Row:
    """The row of a key the new baseline has and the old lacked: a move of a removed key (taken off `gone`), measured or new."""
    origin = _moved_from(metric, family, key, gone, moves)
    if origin is not None:
        was = gone.pop(origin)
        return metric, f"{origin} => {key}", was, value, "rose" if value > was else "moved"
    measured = ratchet_specs.family_named(family).path_keyed and untouched is not None and untouched.holds(key)
    return metric, key, None, value, "measured" if measured else "new"


def diff_metric(metric: str, family: str, before: Mapping[str, float], after: Mapping[str, float], moves: RefRenames,
                untouched: Optional[Untouched] = None) -> List[Row]:
    gone = {k: v for k, v in before.items() if k not in after}
    out: List[Row] = [(metric, key, before[key], after[key], "fell" if after[key] < before[key] else "rose")
                      for key in sorted(set(before) & set(after)) if before[key] != after[key]]
    out += [_added_row(metric, family, key, value, gone, moves, untouched)
            for key, value in sorted((k, v) for k, v in after.items() if k not in before)]
    return out + [(metric, key, value, None, "removed (within the limit)") for key, value in sorted(gone.items())]


def rows_at(ref: str, path: str, family: str = ""):
    parse = scala_rows if family in SCALA or not family else baseline_ratchet.parse
    return parse(trailers.text_at(ref, path))


def measured_rows(texts: Dict[str, str], production: Callable[[], Tuple[str, ...]]) -> Dict[str, Dict[Tuple[str, str], Any]]:
    """{family: the rows of the measure's text for it}; the JS measure's rows of tests and scripts (outside `production`'s
    paths) are reported, never frozen."""
    measured: Dict[str, Dict[Tuple[str, str], Any]] = {
        family: (scala_rows if family in SCALA else baseline_ratchet.parse)(text)
        for family, text in texts.items() if family != "js"}
    if "js" in texts:
        paths = production()
        measured["js"] = {(k, key): v for (k, key), v in baseline_ratchet.parse(texts["js"]).items()
                          if k == "limit" or key.startswith(paths) or key + "/" in paths}
    return measured


def _measured_rows(files: Dict[str, str]) -> Dict[str, Dict[Tuple[str, str], Any]]:
    """{family: the rows the measure wrote to the given files} (family -> its file; "" for none)."""
    texts = {family: ci_machine.read_text(path) for family, path in files_named(files).items()}
    return measured_rows(texts, quality_gates.js_production_paths)


def files_named(files: Mapping[str, str]) -> Dict[str, str]:
    """The families that have a measured-rows file."""
    return {family: path for family, path in files.items() if path}


def _total(label: str, metric: str, family: str, before: Mapping[str, float], after: Mapping[str, float], old: Any, new: Any, rows: List[Row]
           ) -> Total:
    """(metric, rows, sum, rows over the limit before and after, the limit, per-mark counts) of one family's kind."""
    def over(values: Mapping[str, float], lim: float) -> int:
        return sum(1 for v in values.values() if v > lim)
    marks = {m: sum(1 for r in rows if r[4].startswith(m)) for m in MARKS}
    return (label, len(before), len(after), sum(before.values()), sum(after.values()),
            over(before, limit_of(old, metric, family)), over(after, limit_of(new, metric, family)), limit_of(new, metric, family), marks)


def given(measure_files: Optional[Dict[str, str]]) -> Dict[str, str]:
    return measure_files or {}


def head_ref_of(head: Optional[str], files: Mapping[str, str]) -> Optional[str]:
    """The ref the head side is read from: `head`, or none (the working tree) when the measure's rows files are given."""
    return None if files_named(files) else head


def head_rows(measured: Mapping[str, Dict[Tuple[str, str], Any]], family: str, head: Optional[str], baseline: str) -> Dict[Tuple[str, str], Any]:
    return measured[family] if family in measured else rows_at(head or "HEAD", baseline, family)


def changes(sides: List[Tuple[str, str, str, Any, Any]], moves: RefRenames, untouched: Untouched,
            held: Mapping[Tuple[str, str], str]) -> Tuple[List[Row], List[Total]]:
    """Every changed row, and per metric (rows, sum, over the limit) before and after, over each metric's
    (metric, baseline, family, old rows, new rows)."""
    changed: List[Row] = []
    totals: List[Total] = []
    for metric, _baseline, family, old, new in sides:
        before, after = coupling_ratchet.of_kind(old, metric), coupling_ratchet.of_kind(new, metric)
        rows = diff_metric(metric, family, before, after, moves, untouched)
        label = f"{family} {metric}" if ratchet_specs.family_named(family).prefixed else metric
        rows = kept_marks([(label, *row[1:]) for row in rows], held)
        changed += rows
        totals.append(_total(label, metric, family, before, after, old, new, rows))
    return changed, totals


def collect(base: str, head: Optional[str], measure_files: Optional[Dict[str, str]] = None):
    """Every changed row, and per metric (rows, sum, over the limit) before and after. `measure_files`: family -> the file
    of its measured rows ("" or absent for none): the head side read from those instead of `head`'s baselines."""
    files = given(measure_files)
    head_ref = head_ref_of(head, files)
    moves, untouched = RefRenames(renames(base, head_ref)), Untouched.of(base, head_ref)
    measured = _measured_rows(files)
    sides = [(metric, baseline, family, rows_at(base, baseline, family), head_rows(measured, family, head, baseline))
             for metric, baseline, family in METRICS]
    tables = exception_tables()
    return changes(sides, moves, untouched, held_rows(tables, table_texts(head, tables)))


def show(v: Optional[float]) -> str:
    if v is None:
        return "-"
    return str(int(v)) if v == int(v) else f"{round(v, 2):g}"


def markdown(base: str, head: str, changed: List[Row], totals: List[Total]) -> str:
    lines = [f"### Ratchet rows, {base} -> {head}", ""]
    if changed:
        lines += ["| metric | row | before | after | change |", "|---|---|---:|---:|---|"]
        lines += [f"| {m} | `{k}` | {show(a)} | {show(b)} | {mark} |" for m, k, a, b, mark in changed]
    else:
        lines.append("No ratchet row changed.")
    lines += ["", "| metric | limit | rows | sum | fell | rose | new | measured | removed | kept | moved | over the limit |",
              "|---|---:|---|---|---:|---:|---:|---:|---:|---:|---:|---|"]
    for metric, n0, n1, s0, s1, o0, o1, lim, marks in totals:
        lines.append(f"| {metric} | {show(lim)} | {n0} -> {n1} | {show(s0)} -> {show(s1)} | " + " | ".join(str(marks[m]) for m in MARKS) + f" | {o0} -> {o1} |")
    return "\n".join(lines) + "\n"


def tsv(changed: List[Row], totals: List[Total]) -> str:
    lines = ["# metric\trow\tbefore\tafter\tchange"]
    lines += [f"{m}\t{k}\t{show(a)}\t{show(b)}\t{mark}" for m, k, a, b, mark in changed]
    lines.append("# total\tmetric\trows-before\trows-after\tsum-before\tsum-after\tover-before\tover-after\tlimit")
    lines += [f"total\t{m}\t{n0}\t{n1}\t{show(s0)}\t{show(s1)}\t{o0}\t{o1}\t{show(lim)}" for m, n0, n1, s0, s1, o0, o1, lim, _ in totals]
    return "\n".join(lines) + "\n"


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(description="Every ratchet row changed between two refs (scripts/ratchet-diff).")
    parser.add_argument("--base", required=True)
    parser.add_argument("--head", default="")
    for name in ratchet_specs.measured_names():
        parser.add_argument(f"--{name}-rows", default="")
    parser.add_argument("--tsv", action="store_true")
    args = parser.parse_args(argv)
    try:
        head = args.head or "HEAD"
        files = {name: getattr(args, f"{name.replace('-', '_')}_rows") for name in ratchet_specs.measured_names()}
        changed, totals = collect(args.base, head, files)
        measured = any(files.values())
        shown_head = "the working tree (measured)" if measured else head
        sys.stdout.write(tsv(changed, totals) if args.tsv else markdown(args.base, shown_head, changed, totals))
        return 0
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"ratchet_diff: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
