#!/usr/bin/env python3
# Purpose: The coupling exemptions' check (coupling-exemptions.tsv): each row's date, specific why and kind, a row added or loosened under Coupling:
"""THE COUPLING EXEMPTIONS (test/resources/coupling-exemptions.tsv; project/Coupling.scala `Exemptions`): the classes and
packages the fan-out and distance limits do not hold, in the one exception model's columns (exemptions.Table,
docs/design/ratchet-unification.md):

  <kind><TAB><pattern><TAB><added YYYY-MM-DD><TAB><role>: <specific why><TAB><limit|exempt>

The shared engine lints every row (its `added` date, a specific why, a kind the table holds) and holds a row added or
a limit raised (`exempt` is the highest) to a commit carrying `Coupling: <why>` in its final trailer block. A row
needs no measure here: what a class's or package's limit means is the coupling report's (`Coupling.Exemptions`), and a
stale row is the weekly slack list's (`scripts/coupling-report --exemption-slack`). This tool adds the one rule only
coupling has: an AGENT'S ROW ADDED (a fan-out or `package` row) carries the commit's own
`Coupling: exempt <Class> — <reason>` trailer, its reason as specific as the row's.

  coupling_exemptions.py check [--range A..B ...]    exit 1 when the table does not hold"""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from typing import List, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path[:0] = [HERE, *(os.path.join(SCRIPTS, sibling) for sibling in ("ci", "lib"))]  # the engine and the seams beside the rules
import coupling_exemption_history  # noqa: E402
import exemptions  # noqa: E402
import trailers  # noqa: E402
from coupling_exemption_table import ALL_KINDS  # noqa: E402
from coupling_rows import EXEMPTIONS_PATH  # noqa: E402
from seams import tool_files  # noqa: E402

# a row's limit is a number or `exempt`, which the engine reads as no number: a row added, or a number made `exempt` (or raised),
# lands under `Coupling:`; `exempt` made a number, or a number lowered, is a fall
TABLE = exemptions.Table(EXEMPTIONS_PATH, trailers={"Coupling": ALL_KINDS})


def nothing_measured(_key: str) -> bool:
    """The table is judged against no measure here (see the module docstring): no key is `judged`."""
    return False


def problems(text: str, ranges: Sequence[str]) -> List[str]:
    """Why the table (`text`: the file) does not hold, over the pushed `ranges`."""
    return exemptions.refusals(TABLE, text, {}, ranges, judged=nothing_measured)


def check(files: tool_files.Files, ranges: Sequence[str]) -> bool:
    """The exemptions held; says each problem, or how many rows there are."""
    text = files.read_text_or(EXEMPTIONS_PATH, "")
    found = problems(text, ranges)
    if found:
        print(f"THE COUPLING EXEMPTIONS of {EXEMPTIONS_PATH} do not hold:")
        print("\n".join(f"  - {p}" for p in found))
        print(f"  The why: {coupling_exemption_history.REASON_SHAPE}; a row added or loosened lands in a commit with `Coupling: <why>`.")
        for rng in ranges:
            trailers.print_misplaced(rng, "Coupling", EXEMPTIONS_PATH)
    admitted = [rng for rng in ranges if coupling_exemption_history.unadmitted_refused(rng, EXEMPTIONS_PATH)]
    if found or admitted:
        return False
    print(f"coupling exemptions: {len(exemptions.parse(text))} rows, each with its date and a specific why")
    return True


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=["check"])
    parser.add_argument("--range", action="append", default=[])
    args = parser.parse_args(argv)
    files = files or tool_files.Files.here()
    try:
        return 0 if check(files, args.range) else 1
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"coupling_exemptions: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
