#!/usr/bin/env python3
# Purpose: The data tables' check (quality-data-tables.tsv): each row well formed, each table read as data, a row added under Length:
"""THE DATA TABLES (test/resources/quality-data-tables.tsv; quality.DataTables): the hand-written tables kept as Scala
literals that the length ratchet does not hold. The quality measure (scripts/quality-report) writes
`data-table<TAB>key<TAB>lines` for each declared table it read as data (a member `val` of an object of literals,
constructors and collections: no def, branch, lambda or block) and `not-data-table<TAB>key<TAB>line` for one it did not
(the line logic sits on; 0: no such member). Every declared table must be read as data.

The file is a presence table of the one exception model (exemptions.Table, docs/design/ratchet-unification.md): each row's
`added` date, a why leading with what the table holds and no generic phrase, and a row added only in a commit carrying
`Length: <why>`. This tool adds the two things only it knows: a row's shape (four columns, a `<path>:<Owner.member>` key,
no key twice) and the measure's verdict.

  data_tables.py check --current <rows> [--range A..B ...]    exit 1 when the tables do not hold"""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path[:0] = [HERE, *(os.path.join(SCRIPTS, sibling) for sibling in ("ci", "lib"))]  # the engine and the seams beside the rules
import exemptions  # noqa: E402
from seams import tool_files  # noqa: E402

DATA_TABLES = "test/resources/quality-data-tables.tsv"
KIND = "table"
# a presence table (a row admits its key whole; the measure's own "read as data" verdict is its staleness), a row added
# under `Length:`, its why leading with what the table holds
TABLE = exemptions.Table(DATA_TABLES, trailers={"Length": (KIND,)}, limited=False, reason=exemptions.data_table_reason)


def shape_problems(text: str) -> List[str]:
    """What is wrong with a row's SHAPE (the engine reads its date, why, kind and trailer): not four columns, a key that
    is no `<path>:<Owner.member>`, a key declared twice."""
    out: List[str] = []
    seen: set[str] = set()
    for n, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        cols = line.split("\t")
        if len(cols) != 4 or ":" not in cols[1]:
            out.append(f"{DATA_TABLES}:{n}: not `table<TAB><path>:<Owner.member><TAB>added<TAB>why`: {line!r}")
        elif cols[1] in seen:
            out.append(f"{DATA_TABLES}:{n}: {cols[1]} declared twice")
        seen.add(cols[1])
    return out


def of_kind(rows: Mapping[Tuple[str, str], float], kind: str) -> Dict[str, float]:
    return {key: value for (k, key), value in rows.items() if k == kind}


def table_violations(current: Mapping[Tuple[str, str], float], declared: Sequence[str]) -> List[str]:
    """Each declared table the measure did not read as data, one sentence each."""
    data, not_data = of_kind(current, "data-table"), of_kind(current, "not-data-table")
    out = []
    for key in sorted(declared):
        if key in data:
            continue
        line = int(not_data.get(key, 0))
        out.append(f"{key}: line {line} holds a def, branch, lambda or block -- logic, not data" if line
                   else f"{key}: no member val of an object by that name")
    return out


def problems(text: str, current: Mapping[Tuple[str, str], float], ranges: Sequence[str]) -> List[str]:
    """Why the tables (`text`: the file) do not hold against the measure `current` and the pushed `ranges`."""
    declared = sorted(key for kind, key in exemptions.parse(text) if kind == KIND)
    found = shape_problems(text)
    found += exemptions.refusals(TABLE, text, {(KIND, key): 1.0 for key in declared}, ranges)
    return found + table_violations(current, declared)


def check(files: tool_files.Files, current: Mapping[Tuple[str, str], float], ranges: Sequence[str]) -> bool:
    """The data tables held; says each problem, or how many are declared."""
    text = files.read_text_or(DATA_TABLES, "")
    found = problems(text, current, ranges)
    if found:
        print(f"THE DATA TABLES of {DATA_TABLES} do not hold:")
        print("\n".join(f"  - {p}" for p in found))
        print("  A table is a member val of an object built only of literals, names, constructors and collections: move"
              " the logic out of it (a val or def of its own beside it), or drop its row and split it.")
        return False
    print(f"data tables: {len(exemptions.parse(text))} declared, every one read as data")
    return True


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=["check"])
    parser.add_argument("--current", required=True)
    parser.add_argument("--range", action="append", default=[])
    args = parser.parse_args(argv)
    files = files or tool_files.Files.here()
    try:
        current = exemptions.measured_rows(files.read_text(args.current))
        return 0 if check(files, current, args.range) else 1
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"data_tables: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
