"""THE COMMAND LINE the exception tables' checks share (data_tables.py, coupling_exemptions.py): `<tool> check [--range A..B ...]`
and the tool's own options, run through its `check(files, args)`; exit 0 when the table holds, 1 when it does not, 2 on an
error (a file or git command failing). Importing it puts the engine's neighbours (scripts/ci, scripts/lib) on the path."""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from typing import Callable, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path[:0] = [HERE, *(os.path.join(SCRIPTS, sibling) for sibling in ("ci", "lib"))]  # the engine and the seams beside the rules
from seams import tool_files  # noqa: E402


def main(name: str, doc: str, argv: Sequence[str], files: Optional[tool_files.Files],
         check: Callable[[tool_files.Files, argparse.Namespace], bool],
         options: Callable[[argparse.ArgumentParser], None] = lambda parser: None) -> int:
    """Parse `argv` (`check`, the tool's `options`, `--range`) and run `check` over `files` (default: the checkout's)."""
    parser = argparse.ArgumentParser(description=doc)
    parser.add_argument("command", choices=["check"])
    options(parser)
    parser.add_argument("--range", action="append", default=[])
    args = parser.parse_args(argv)
    try:
        return 0 if check(files or tool_files.Files.here(), args) else 1
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"{name}: {e}", file=sys.stderr)
        return 2


def verdict(title: str, found: Sequence[str], hint: str, held: str) -> bool:
    """Say a table's check: each problem under `title` and the `hint` (False), or the `held` line (True)."""
    if found:
        print(title)
        print("\n".join(f"  - {p}" for p in found))
        print(f"  {hint}")
        return False
    print(held)
    return True


def measured_main(name: str, doc: str, argv: Sequence[str], files: Optional[tool_files.Files],
                  check: Callable[[tool_files.Files, str, Sequence[str]], bool]) -> int:
    """`main` of a check judged against the measure's rows: `<tool> check --current <rows> [--range A..B ...]`, `check` taking
    the files, the rows' text and the ranges."""
    return main(name, doc, argv, files, lambda held, args: check(held, held.read_text(args.current), args.range),
                lambda parser: parser.add_argument("--current", required=True))
