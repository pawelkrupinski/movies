"""WHAT A COMMIT DID TO A TSV'S ROWS besides adding an exception: a row renamed (the same kind and the same columns after the
key, under another key: the rename rule keeps its row, no new exception) and a row that fell (gone, or its last column,
a number, lowered). Pure functions over two texts; weekly_exceptions.py lists neither as an addition and reports both
as the escapes a review need not read."""
from __future__ import annotations

from typing import Dict, List, Tuple

Key = Tuple[str, ...]


def rows_of(text: str) -> List[str]:
    return [line for line in text.splitlines() if line.strip() and not line.startswith("#")]


def _shape(line: str) -> Tuple[str, Tuple[str, ...]]:
    """(kind, the columns after the key): what a rename keeps. A row of fewer than four columns (a baseline's kind, key and
    number) keeps nothing that tells a rename from another row of the same number, so its shape is the whole line."""
    cols = line.split("\t")
    return cols[0], tuple(cols[2:]) if len(cols) > 3 else (line,)


def _key(line: str) -> Key:
    return tuple(line.split("\t")[:2])


def renamed(before: str, after: str) -> List[str]:
    """The rows of `after` whose key `before` lacked and that `before` held, key aside, under a key `after` lacks."""
    old, new = {_key(r): r for r in rows_of(before)}, {_key(r): r for r in rows_of(after)}
    gone = {_shape(row) for key, row in old.items() if key not in new}
    return [row for key, row in new.items() if key not in old and _shape(row) in gone]


def fell(before: str, after: str) -> List[str]:
    """The rows of `before` that fell in `after`: gone (a renamed one is no fall), or the last column lowered."""
    old, new = {_key(r): r for r in rows_of(before)}, {_key(r): r for r in rows_of(after)}
    moved = {_shape(row) for row in renamed(before, after)}
    out: List[str] = []
    for key, row in old.items():
        if key not in new:
            if _shape(row) not in moved:
                out.append(row)
        elif _lowered(row.split("\t")[-1], new[key].split("\t")[-1]):
            out.append(row)
    return out


def _lowered(was: str, now: str) -> bool:
    try:
        return float(now) < float(was)
    except ValueError:
        return False


def counts(before: str, after: str) -> Dict[str, int]:
    return {"rename": len(renamed(before, after)), "fall": len(fell(before, after))}
