#!/usr/bin/env python3
# Purpose: The data tables' check (quality/baselines/quality-data-tables.tsv): each row well formed, each table read as data, a row added under Length:
"""THE DATA TABLES (quality/baselines/quality-data-tables.tsv; ratchets.quality.DataTables): the hand-written tables kept as Scala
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

import os
import sys
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (puts the engine and the seams on the path)
import exemptions  # noqa: E402
from ratchets import source_kinds  # noqa: E402  (the JS/TS, Swift and Kotlin source rules a row may keep a key past)
from ratchets.seams import tool_files  # noqa: E402  (the library's: table_cli hands it its checkout)

DATA_TABLES = "quality/baselines/quality-data-tables.tsv"
KIND = "table"
# a presence table (a row admits its key whole; the measure's own "read as data" verdict is its staleness), a row added
# under `Length:`, its why leading with what the table holds
TABLE = exemptions.Table(DATA_TABLES, trailers={"Length": (KIND,)}, limited=False, reason=exemptions.data_table_reason)
# THE QUALITY EXCEPTIONS (scripts/ci/quality_ratchet.py's QUALITY_EXCEPTIONS, 2026-12-16): the data tables' sibling, a key past a
# quality limit kept on purpose in any language; its rows are checked by quality_exception_rows.py, its limits by the ratchets
QUALITY_TABLE = exemptions.Table("test/resources/quality-exceptions.tsv", trailers={
    "Complexity": ("cognitive", "cyclomatic", "inner-defs") + source_kinds.TRAILERS["Complexity"],
    "Design": source_kinds.TRAILERS["Design"], "Length": ("method-lines", "file-lines", "test-method-lines"), "Duplication": ("copies",),
    "Coupling": ("cycle", "ce", "module-edge", "databag", "datafanout", "logic-fanout", "collaborator-distance"), "Typing": ("pyright",)}, standing="Functions, files, clone groups and cycles kept past a quality limit")


def shape_problems(text: str) -> List[str]:
    """What is wrong with a row's SHAPE (the engine reads its date, why, kind and trailer): not four columns, a key that
    is no `<path>:<Owner.member>`, a key declared twice."""
    return table_cli.shape_problems(DATA_TABLES, text, "table<TAB><path>:<Owner.member><TAB>added<TAB>why", lambda cols: ":" in cols[1])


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


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    return table_cli.measured_main("data_tables", __doc__ or "", argv, files, DATA_TABLES,
                                   f"THE DATA TABLES of {DATA_TABLES} do not hold:",
                                   "A table is a member val of an object built only of literals, names, constructors and collections: move the logic out of it (a val or def of its own beside it), or drop its row and split it.",
                                   problems, lambda text: f"data tables: {len(exemptions.parse(text))} declared, every one read as data")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
