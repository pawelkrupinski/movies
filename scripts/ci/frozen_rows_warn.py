#!/usr/bin/env python3
# Purpose: The pre-push `frozenrows` WARN: the frozen rows of every ratchet that sit in files a push touches and did not fall (CLAUDE.md, "Fix ratcheted code in the area you touch"); never a refusal
"""FIX RATCHETED CODE IN THE AREA YOU TOUCH (the owner, 2026-12-07; CLAUDE.md, "Design rules"): a change touching a file with
frozen rows fixes them while there. The warning is the shared library's (`ratchets.frozen_rows_warn`, vendor/ratchets); this entry
only says where movies' frozen rows live: every registered ratchet's baseline (scripts/ci/ratchet_specs.py: the same baselines
`scripts/ratchet-diff` reads), labelled by its family as the diff prints it. A WARNING: the exit is 0 whatever it finds.

usage: frozen_rows_warn.py [--range A..B]...   (the first range's base to the last range's head; none: nothing to say)
"""
from __future__ import annotations

import os
import sys
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "ratchets_lib")]  # ratchet_specs beside it; ratchets_path under `python3 -I` too
import ratchet_specs  # noqa: E402
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import frozen_rows_warn  # noqa: E402


def baseline_flags() -> List[str]:
    """One `--baseline` per registered baseline file, labelled `<family>` where the diff prints `<family> <kind>` and bare otherwise."""
    flags: List[str] = []
    for baseline, label in dict.fromkeys((f.baseline, f.name if f.prefixed else "") for f in ratchet_specs.FAMILIES):
        flags += ["--baseline", f"{label}={baseline}"]
    return flags


if __name__ == "__main__":
    sys.exit(frozen_rows_warn.main([*baseline_flags(), "--any-number", "--unreadable-exit", "2", *sys.argv[1:]]))
