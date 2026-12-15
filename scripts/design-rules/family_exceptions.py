#!/usr/bin/env python3
# Purpose: The Python and JS/TS families kept on purpose (family-exceptions.tsv): each row's date, specific why and Design: trailer
"""THE PYTHON AND JS/TS FAMILIES KEPT ON PURPOSE (test/resources/family-exceptions.tsv; CLAUDE.md, "A family of implementations
is reviewed as one"): a family of implementations past `family-score` whose shape stays, a dated row

  family<TAB><root: path:Name><TAB><added YYYY-MM-DD><TAB><role>: <why the family stays as it is><TAB><limit: its score>

The quality ratchets leave such a family's rows to the table while its score stays within the limit (scripts/lib/code_tools/
family_rows.py, left_to_table: past it, the rows are held again, a new row refused outright). This check holds the rows
themselves, as every exception table's (exemptions.refusals): a row's date and SPECIFIC why, its kind, and a row added or
loosened carrying `Design: <why>` in its commit's final trailer block. The weekly and monthly reports list the rows
(exception_tables.py). Run by the pre-push `pyquality` and `jsquality` checks beside the design rules.

  family_exceptions.py check [--languages py,js] [--range A..B ...]   exit 1 when the rows do not hold, 2 on an error"""
from __future__ import annotations

import argparse
import os
import sys
from typing import List, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (puts the engine and the seams on the path)
import exemptions  # noqa: E402
from seams import tool_files  # noqa: E402

EXCEPTIONS = "test/resources/family-exceptions.tsv"  # scripts/lib/family_measure/family_rows.py's EXCEPTIONS
TABLE = exemptions.Table(EXCEPTIONS, trailers={"Design": ("family",)}, standing="Python and JS/TS families kept on purpose")


def problems(text: str, ranges: Sequence[str]) -> List[str]:
    """Why the rows do not hold: the one exception check over the table alone (its limits are the quality ratchets')."""
    return exemptions.refusals(TABLE, text, {}, ranges, lambda _: False)


def check(files: tool_files.Files, args: argparse.Namespace) -> bool:
    found = problems(files.read_text_or(EXCEPTIONS, ""), args.range)
    for line in [f"THE FAMILIES KEPT ON PURPOSE ({EXCEPTIONS}) refuse:"] * bool(found) + [f"  - {p}" for p in found]:
        print(line)
    return not found


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    return table_cli.main("family_exceptions", __doc__ or "", argv, files, check, languages)


def languages(parser: argparse.ArgumentParser) -> None:
    """`--languages`, taken as the design rules' checks take it (the table holds every language's rows alike)."""
    parser.add_argument("--languages", default="py,js")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
