"""THE COMMAND LINE the exception tables' checks share (data_tables.py, family_exceptions.py, ...), movies' entry to the shared
library's `ratchets.table_cli` (vendor/ratchets): `<tool> check [--range A..B ...]` and the tool's own options, run through its
`check(files, args)`; exit 0 when the table holds, 1 when it does not, 2 on an error. This file hands the library the checkout it
asks of its caller (default: the working directory's files and repository, scripts/ratchets_lib/movies_checkout.py), and puts the
engine's neighbours (scripts/ci, scripts/lib) on the path for the tools that import it."""
from __future__ import annotations

import argparse
import os
import sys
from typing import Callable, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path[:0] = [HERE, *(os.path.join(SCRIPTS, sibling) for sibling in ("ci", "lib", "ratchets_lib"))]  # the engine and the seams beside the rules
import movies_checkout  # noqa: E402
from ratchets import table_cli as library  # noqa: E402
from ratchets.seams import tool_files  # noqa: E402
from ratchets.table_cli import Rows as Rows, shape_problems as shape_problems  # noqa: E402  (re-exported)
import exemptions  # noqa: E402


def main(name: str, doc: str, argv: Sequence[str], files: Optional[tool_files.Files],
         check: Callable[[tool_files.Files, argparse.Namespace], bool],
         options: Callable[[argparse.ArgumentParser], None] = lambda parser: None) -> int:
    return library.main(name, doc, argv, files or movies_checkout.here().files, check, options)


def measured_main(name: str, doc: str, argv: Sequence[str], files: Optional[tool_files.Files], path: str, title: str, hint: str,
                  problems: Callable[[str, Rows, Sequence[str]], list[str]], held: Callable[[str], str]) -> int:
    return library.measured_main(name, doc, argv, files or movies_checkout.here().files, path, title, hint, problems, held)


def rows_main(name: str, doc: str, argv: Sequence[str], files: Optional[tool_files.Files], table: exemptions.Table, title: str) -> int:
    return library.rows_main(name, doc, argv, files or movies_checkout.here().files, movies_checkout.here().repo, table, title)
