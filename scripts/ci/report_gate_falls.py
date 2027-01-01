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

  python3 scripts/ci/report_gate_falls.py uncovered|mutants [--root DIR] [--out FILE]
      prints each fall applied (`<file> <before> -> <after>`) and how many; --out: a copy of the rewritten baseline
      exit 0 written (falls or none), 2 could not measure (no report, an unreadable one, no baseline)"""
from __future__ import annotations

import argparse
import os
import sys
from typing import Callable, Dict, List, NamedTuple, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "ratchets_lib")]  # ratchets_path under `python3 -I` too
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import baseline_ratchet, gate_run, mutants_gate, report_gate, tool_git, uncovered_gate  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402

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


def fall_lines(falls: List[Fall]) -> List[str]:
    show = baseline_ratchet.show
    return [f"  {fall.path} {show(fall.before)} -> {show(fall.after)}" for fall in falls] + [
        f"{len(falls)} file(s) fell by {show(sum(fall.before - fall.after for fall in falls))}, recorded in the run's baseline"]


def write_falls(checkout: Checkout, gate: str, out: str) -> int:
    measure = MEASURES[gate]
    spec = report_gate.spec_for(checkout.registry, measure)
    found = report_gate.counts(checkout, measure)
    rows, falls = recorded(measure.kind, spec.read(checkout.files.read_text(spec.baseline)), found, checkout.files.is_file)
    text = baseline_ratchet.baseline_text(spec, rows)
    checkout.files.write_text(spec.baseline, text)
    if out:
        checkout.files.write_text(out, text)
    print("\n".join(fall_lines(falls)))
    return 0


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("gate", choices=sorted(MEASURES))
    parser.add_argument("--root", default=".")
    parser.add_argument("--out", default="")
    args = parser.parse_args(argv)

    def run(git: tool_git.Git, checkout: Checkout, parsed: argparse.Namespace) -> int:
        return write_falls(checkout, parsed.gate, parsed.out)
    return gate_run.run_in(f"{args.gate} falls", args, run)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
