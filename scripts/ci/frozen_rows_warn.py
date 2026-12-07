#!/usr/bin/env python3
# Purpose: The pre-push `frozenrows` WARN: the frozen rows of every ratchet that sit in files a push touches and did not fall (CLAUDE.md, "Fix ratcheted code in the area you touch"); never a refusal
"""FIX RATCHETED CODE IN THE AREA YOU TOUCH (the owner, 2026-12-07; CLAUDE.md, "Design rules"): a change touching a file with
frozen rows fixes them while there. This lists, for a push's range, every frozen row of every registered ratchet
(scripts/ci/ratchet_specs.py: the same baselines `scripts/ratchet-diff` reads) whose source file the range changed and whose
value did not fall, so a lane's report can say why it left one. A WARNING: the exit is 0 whatever it finds.

usage: frozen_rows_warn.py [--range A..B]...   (the first range's base to the last range's head; none: nothing to say)
"""
from __future__ import annotations

import argparse
import os
import sys
from typing import Dict, List, NamedTuple, Optional, Sequence, Set, Tuple

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ratchet_diff  # noqa: E402
import ratchet_specs  # noqa: E402
import tool_git  # noqa: E402

SHOWN_FILES = 15
Rows = Dict[Tuple[str, str], Dict[str, float]]  # (family, kind) -> {key: value}


class Held(NamedTuple):
    """One frozen row a push touched the file of and left as it was."""
    path: str
    metric: str
    key: str
    value: float


def sources_of(key: str) -> List[str]:
    """The files a row's key names: `<path>`, `<path>:<member>`, `<path>|<path>`, `<path>:<kind>` (class and package keys name none)."""
    return key.partition(":")[0].split("|")


def not_fallen(before: Rows, after: Rows, touched: Set[str]) -> List[Held]:
    """The rows of `after` present in `before` at the same or a higher value, whose source file `touched` holds (pure)."""
    held: List[Held] = []
    for (family, kind), rows in after.items():
        metric = f"{family} {kind}" if family else kind
        for key, value in rows.items():
            if key in before.get((family, kind), {}) and value >= before[(family, kind)][key]:
                held += [Held(path, metric, key, value) for path in sources_of(key) if path in touched]
    return sorted(held)


def report(held: Sequence[Held]) -> str:
    """The warning: one line a file, its rows counted per metric, the first SHOWN_FILES files (pure)."""
    if not held:
        return ""
    per_file: Dict[str, Dict[str, int]] = {}
    for h in held:
        counts = per_file.setdefault(h.path, {})
        counts[h.metric] = counts.get(h.metric, 0) + 1
    lines = [f"WARN frozen-rows: {len(held)} frozen ratchet row(s) in {len(per_file)} file(s) this push touches did not fall "
             "(CLAUDE.md, \"Fix ratcheted code in the area you touch\": fix them and record the fall with the ratchet's --update, "
             "or say in the report why not; `scripts/ratchet-diff <base>..HEAD` lists the rows):"]
    for path, counts in list(per_file.items())[:SHOWN_FILES]:
        lines.append(f"  {path}: " + ", ".join(f"{metric} x{n}" for metric, n in sorted(counts.items())))
    if len(per_file) > SHOWN_FILES:
        lines.append(f"  ... and {len(per_file) - SHOWN_FILES} more file(s)")
    return "\n".join(lines)


def rows_of(ref: str) -> Rows:
    """Every frozen row of every registered ratchet at `ref` (the baselines the ratchet diff reads)."""
    out: Rows = {}
    for kind, baseline, family in ratchet_specs.metrics():
        scoped = family if ratchet_specs.family_named(family).prefixed else ""
        out[(scoped, kind)] = {key: float(value) for (k, key), value in ratchet_diff.rows_at(ref, baseline, family).items() if k == kind}
    return out


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(description="Warns of frozen ratchet rows in files a push touches that did not fall.")
    parser.add_argument("--range", action="append", default=[])
    args = parser.parse_args(argv)
    if not args.range:
        return 0
    base, head = args.range[0].partition("..")[0], args.range[-1].rpartition("..")[2]
    touched = set(tool_git.Git.here().text("diff", "--name-only", "-z", base, head).split("\0")) - {""}
    text = report(not_fallen(rows_of(base), rows_of(head), touched))
    if text:
        print(text, file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
