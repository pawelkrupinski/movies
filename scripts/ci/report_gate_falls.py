#!/usr/bin/env python3
# Purpose: The weekly report gates' falls recorded by the run itself: the baseline with every measured fall applied (never a rise), for the gate to judge rises only and the run to upload
"""THE WEEKLY FALLS (the owner's fall lock meets a measure no push takes): the library's report gates (ratchets.uncovered_gate,
ratchets.mutants_gate) refuse a file below its baseline row until a push records it, but coverage and mutation are measured only by
the weekly code-reports workflow, so no push can: every improvement a lane landed made the next weekly run red (Code reports
52637982434, 52976613528). This tool runs first in the gate's step: it rewrites the checked-in baseline IN THE RUN'S CHECKOUT with
every measured fall applied and no rise, then the library's own `check` judges what is left -- a rise, a new file, a thin measure --
and the run uploads the rewritten baseline, so recording the falls is one download and one commit (falls need no trailer).

A fall is applied only where it was measured: a baseline file the reports name with a lower count (0 drops its row), or a file the
checkout no longer has. A file still in the checkout that no report names (its module's report missing) keeps its row, so the gate
still refuses it as unmeasured. A rise or a new file is never applied: the gate fails on it.

THE MUTANTS INTRODUCTION (CLAUDE.md's "THE INTRODUCTION"; the owner, 2026-12-25, "mutants freeze-then-cut"): a module's FIRST full
mutation measurement is frozen as its baseline, which only falls after. "Never measured" and "measured to zero" look alike in the
baseline (no rows), so the modules already introduced are the `module` rows of INTRODUCTIONS (date, why, limit: the files frozen). A
production module with no row there has every file the reports name with a survivor written as its row, and its row added to the
table, both in the run's checkout (--out, --introductions-out: the artifact a commit carrying `Mutation:` takes them from). A module
counts as measured only when a report names a file of each of its shards (test/resources/mutation-shards.tsv; a stryker4s report lists
every mutated file, one with no mutant too): a module or shard whose job failed or wrote no report is could not measure (exit 2,
after the measured modules are written), never introduced at 0 nor read as all fallen.

  python3 scripts/ci/report_gate_falls.py uncovered|mutants [--root DIR] [--out FILE] [--introductions-out FILE] [--date D] [--run NAME]
      prints each fall applied (`<file> <before> -> <after>`) and how many, each module introduced; --out: a copy of the
      rewritten baseline; mutants: --introductions-out a copy of the introductions table, --date the introduction's (needed
      when one is), --run what measured it (the introduction's why names it)
      exit 0 written (falls or none), 2 could not measure (no report, an unreadable one, no baseline, a module or shard unmeasured)"""
from __future__ import annotations

import argparse
import os
import sys
from typing import Callable, Dict, List, Mapping, NamedTuple, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "ratchets_lib")]  # ratchets_path under `python3 -I` too
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import baseline_ratchet, exemptions, gate_run, mutants_gate, report_gate, tool_git, uncovered_gate  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from mutation_modules import PRODUCTION_MODULES, SHARD_FILE, SHARDED_MODULES, pinned_shards  # noqa: E402  the mutation rows' modules and shards

INTRODUCTIONS = os.path.join("test", "resources", "mutants-introductions.tsv")
MODULE = "module"

MEASURES = {"uncovered": uncovered_gate.MEASURE, "mutants": mutants_gate.MEASURE}

Rows = Dict[Tuple[str, str], float]


class Fall(NamedTuple):
    path: str
    before: float
    after: float


def recorded(kind: str, baseline: Rows, measured: Dict[str, int], exists: Callable[[str], bool]) -> Tuple[Rows, List[Fall]]:
    """The baseline with the measured falls of `kind` applied (a row at 0 dropped), and those falls; every other row as it was."""
    rows: Rows = {}
    falls: List[Fall] = []
    for (row_kind, key), before in baseline.items():
        after = measured.get(key, None if exists(key) else 0)
        if row_kind != kind or after is None or after >= before:
            rows[(row_kind, key)] = before
            continue
        falls.append(Fall(key, before, float(after)))
        if after:
            rows[(row_kind, key)] = float(after)
    return rows, sorted(falls)


class Introduction(NamedTuple):
    module: str
    rows: Dict[str, int]   # its files with a survivor -> how many


class Modules(NamedTuple):
    """Which production modules a full run measured, and what it measured in those never introduced."""
    introductions: List[Introduction]
    unmeasured: List[str]   # why each module not measured in full is not (a missing report or shard)


def module_of(path: str) -> str:
    return path.split("/", 1)[0]


def missing_shards(module: str, measured: Sequence[str], pinned_text: str) -> str:
    """Why `module` is not measured in full ("" when it is): no measured file at all, or shards none of whose files a report names."""
    count = SHARDED_MODULES.get(module, 0)
    if not count:
        return "" if measured else f"{module}: no report names a file of it (its mutation job failed or wrote none)"
    pinned = pinned_shards(pinned_text, module)
    reached = {pinned[path] for path in measured if path in pinned}
    missing = [str(shard) for shard in range(1, count + 1) if shard not in reached]
    return f"{module}: no report names a file of shard(s) {', '.join(missing)} (their mutation jobs failed or wrote none)" if missing else ""


def modules_measured(found: Mapping[str, int], introduced: Sequence[str], pinned_text: str) -> Modules:
    """Every production module's standing: measured in full or not; each measured one never introduced, with its survivors."""
    introductions: List[Introduction] = []
    unmeasured: List[str] = []
    for module in PRODUCTION_MODULES:
        measured = sorted(path for path in found if module_of(path) == module)
        why = missing_shards(module, measured, pinned_text)
        if why:
            unmeasured.append(why)
        elif module not in introduced:
            introductions.append(Introduction(module, {path: found[path] for path in measured if found[path]}))
    return Modules(introductions, unmeasured)


def with_introductions(kind: str, rows: Rows, introductions: Sequence[Introduction]) -> Rows:
    """`rows` with each introduced module's rows replaced by its measured survivors: the state the introduction freezes."""
    fresh = {introduction.module for introduction in introductions}
    kept = {(row_kind, key): value for (row_kind, key), value in rows.items() if row_kind != kind or module_of(key) not in fresh}
    return {**kept, **{(kind, path): float(count) for introduction in introductions for path, count in introduction.rows.items()}}


def introduction_row(introduction: Introduction, date: str, run: str) -> str:
    survivors = sum(introduction.rows.values())
    why = (f"mutation introduction: the module's first full mutation measurement ({run}) froze its {len(introduction.rows)} "
           f"file(s) with {survivors} surviving mutants as baseline rows, which only fall after")
    return f"{MODULE}\t{introduction.module}\t{date}\t{why}\t{len(introduction.rows)}\n"


def introduction_lines(modules: Modules) -> List[str]:
    return [f"{i.module}: introduced, {len(i.rows)} file(s) with {sum(i.rows.values())} surviving mutants frozen as its rows"
            for i in modules.introductions] + [f"could not measure: {why}" for why in modules.unmeasured]


def fall_lines(falls: List[Fall]) -> List[str]:
    show = baseline_ratchet.show
    return [f"  {fall.path} {show(fall.before)} -> {show(fall.after)}" for fall in falls] + [
        f"{len(falls)} file(s) fell by {show(sum(fall.before - fall.after for fall in falls))}, recorded in the run's baseline"]


class Outputs(NamedTuple):
    baseline: str        # --out: a copy of the rewritten baseline ("" none)
    introductions: str   # --introductions-out: a copy of the introductions table ("" none)
    date: str            # an introduction's date, read once at the root
    run: str             # what measured it


class Recorded(NamedTuple):
    rows: Rows         # the baseline to write
    table: str         # the introductions table to write
    modules: Modules


def with_modules(kind: str, rows: Rows, found: Mapping[str, int], table: str, pinned_text: str, outputs: Outputs) -> Recorded:
    """THE MUTANTS INTRODUCTION, decided over what was read: each measured module the table lacks frozen and given its row."""
    introduced = [key for row_kind, key in exemptions.parse(table) if row_kind == MODULE]
    modules = modules_measured(found, introduced, pinned_text)
    if modules.introductions and not outputs.date:
        raise ValueError(f"{', '.join(i.module for i in modules.introductions)} would be introduced: give the introduction's --date")
    rows_added = "".join(introduction_row(introduction, outputs.date, outputs.run) for introduction in modules.introductions)
    return Recorded(with_introductions(kind, rows, modules.introductions), table + rows_added, modules)


def write_falls(checkout: Checkout, gate: str, outputs: Outputs) -> int:
    measure = MEASURES[gate]
    spec = report_gate.spec_for(checkout.registry, measure)
    found = report_gate.counts(checkout, measure)
    rows, falls = recorded(measure.kind, spec.read(checkout.files.read_text(spec.baseline)), found, checkout.files.is_file)
    result = Recorded(rows, "", Modules([], []))
    if gate == "mutants":
        result = with_modules(measure.kind, rows, found, exemptions.text_of(checkout.files, INTRODUCTIONS),
                              checkout.files.read_text(SHARD_FILE), outputs)
        write(checkout, INTRODUCTIONS, outputs.introductions, result.table)
    write(checkout, spec.baseline, outputs.baseline, baseline_ratchet.baseline_text(spec, result.rows))
    print("\n".join(introduction_lines(result.modules) + fall_lines(falls)))
    return 2 if result.modules.unmeasured else 0


def write(checkout: Checkout, path: str, copy: str, text: str) -> None:
    checkout.files.write_text(path, text)
    if copy:
        checkout.files.write_text(copy, text)


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("gate", choices=sorted(MEASURES))
    parser.add_argument("--root", default=".")
    parser.add_argument("--out", default="")
    parser.add_argument("--introductions-out", default="")
    parser.add_argument("--date", default="", help="an introduction's date, YYYY-MM-DD (the workflow passes the run's)")
    parser.add_argument("--run", default="a local run")
    args = parser.parse_args(argv)
    outputs = Outputs(args.out, args.introductions_out, args.date, args.run)

    def run(git: tool_git.Git, checkout: Checkout, parsed: argparse.Namespace) -> int:
        return write_falls(checkout, parsed.gate, outputs)
    return gate_run.run_in(f"{args.gate} falls", args, run)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
