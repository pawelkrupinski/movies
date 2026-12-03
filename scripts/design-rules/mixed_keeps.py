#!/usr/bin/env python3
# Purpose: The mixed keeps' check (scala-mixed-keeps.tsv): a mixed row kept as thin dispatch carries a recorded reason, and a keep of a row gone is stale
"""THE MIXED KEEPS (test/resources/scala-mixed-keeps.tsv; the owner, 2026-12-03, "measure honesty"): a lane that leaves a
`mixed` row of scala-mixed-baseline.tsv standing and calls the method THIN DISPATCH (it only dispatches on what a
collaborator decided; the IO call heads a branch) says so here, with a SPECIFIC reason, instead of in its report alone:

  keep<TAB><path>:<Owner.method><TAB><added YYYY-MM-DD><TAB>thin dispatch: <what it dispatches on, and why the IO cannot move down>

The file is a presence table of the one exception model (exemptions.Table, docs/design/ratchet-unification.md): each row's
date and specific why, a row added only in a commit carrying `Design: <why>`, a keep of a method that is no longer a mixed
row (fixed, or gone) stale until struck. The weekly report lists each row added; the MONTHLY one lists every standing keep
(weekly_exceptions.py --standing) so the owner can strike one and have the method split.

  mixed_keeps.py check --current <rows> [--range A..B ...]    exit 1 when the keeps do not hold"""
from __future__ import annotations

import argparse
import os
import sys
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (puts the engine and the seams on the path)
import exemptions  # noqa: E402
from seams import tool_files  # noqa: E402

KEEPS = "test/resources/scala-mixed-keeps.tsv"
KEEP = "keep"
MEASURED = "mixed"  # the kind of the quality measure's rows (scala-mixed-baseline.tsv)
TABLE = exemptions.Table(KEEPS, trailers={"Design": (KEEP,)}, only_kinds=(KEEP,), limited=False,
                         standing="Mixed rows kept as thin dispatch")


def shape_problems(text: str) -> List[str]:
    """A row's SHAPE: four columns, a `<path>:<Owner.method>` key, a why leading `thin dispatch:`, no key twice."""
    out: List[str] = []
    seen: set[str] = set()
    for n, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        cols = line.split("\t")
        if len(cols) != 4 or ":" not in cols[1] or not cols[3].startswith("thin dispatch:"):
            out.append(f"{KEEPS}:{n}: not `keep<TAB><path>:<Owner.method><TAB>added<TAB>thin dispatch: <why>`: {line!r}")
        elif cols[1] in seen:
            out.append(f"{KEEPS}:{n}: {cols[1]} kept twice")
        seen.add(cols[1])
    return out


def problems(text: str, current: Mapping[Tuple[str, str], float], ranges: Sequence[str]) -> List[str]:
    """Why the keeps do not hold against the measure `current` and the pushed `ranges`."""
    mixed: Dict[Tuple[str, str], float] = {(KEEP, key): value for (kind, key), value in current.items() if kind == MEASURED}
    return shape_problems(text) + exemptions.refusals(TABLE, text, mixed, ranges)


def check(files: tool_files.Files, current: Mapping[Tuple[str, str], float], ranges: Sequence[str]) -> bool:
    text = files.read_text_or(KEEPS, "")
    found = problems(text, current, ranges)
    if found:
        print(f"THE MIXED KEEPS of {KEEPS} do not hold:")
        print("\n".join(f"  - {p}" for p in found))
        print("  A kept mixed row says why it is thin dispatch; a keep of a method that is no longer a mixed row is struck.")
        return False
    print(f"mixed keeps: {len(exemptions.parse(text))} kept, each with its reason")
    return True


def measured_option(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--current", required=True)


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    return table_cli.main("mixed_keeps", __doc__ or "", argv, files,
                          lambda held, args: check(held, exemptions.measured_rows(held.read_text(args.current)), args.range),
                          measured_option)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
