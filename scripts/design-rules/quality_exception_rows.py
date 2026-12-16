#!/usr/bin/env python3
# Purpose: The quality exceptions' rows (quality-exceptions.tsv): each row's date, specific why and its kind's trailer
"""THE QUALITY EXCEPTIONS' ROWS (test/resources/quality-exceptions.tsv; scripts/ci/quality_ratchet.py's QUALITY_EXCEPTIONS says
what the table holds): a function, file, clone group, cycle or annotation debt past a quality limit kept on purpose, in any language. The
quality ratchets hold each kept key to its row's limit (baseline_ratchet.Spec.exceptions); this check holds the rows
themselves, as every exception table's (exemptions.refusals): a row's date and SPECIFIC why, its kind, and a row added or
loosened carrying its kind's trailer (`Complexity:`, `Length:`, `Duplication:`, `Coupling:`, `Typing: <why>`) in its commit's
final trailer block. The weekly and monthly reports list the rows (exception_tables.py). Run by the pre-push quality checks.

  quality_exception_rows.py check [--range A..B ...]   exit 1 when the rows do not hold, 2 on an error"""
from __future__ import annotations

import argparse
import os
import sys
from typing import List, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (puts the engine and the seams on the path)
import exemptions  # noqa: E402
import data_tables  # noqa: E402
from seams import tool_files  # noqa: E402

TABLE = data_tables.QUALITY_TABLE


def problems(text: str, ranges: Sequence[str]) -> List[str]:
    """Why the rows do not hold: the one exception check over the table alone (its limits are the quality ratchets')."""
    return exemptions.refusals(TABLE, text, {}, ranges, lambda _: False)


def check(files: tool_files.Files, args: argparse.Namespace) -> bool:
    found = problems(files.read_text_or(TABLE.path, ""), args.range)
    for line in [f"THE QUALITY EXCEPTIONS ({TABLE.path}) refuse:"] * bool(found) + [f"  - {p}" for p in found]:
        print(line)
    return not found


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    return table_cli.main("quality_exception_rows", __doc__ or "", argv, files, check, languages)


def languages(parser: argparse.ArgumentParser) -> None:
    """`--languages`, taken as the design rules' checks take it (the table holds every language's rows alike)."""
    parser.add_argument("--languages", default="")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
