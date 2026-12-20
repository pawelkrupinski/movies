#!/usr/bin/env python3
"""THE NAMING LINT (the owner's "names must match behaviour", 2026-11-19): movies' entry to the shared library's
(vendor/ratchets, ratchets.naming_lint), over every language the registry's design-languages names. In the pre-push hook's
quality, pyquality and jsquality checks.

  RULE 1, BLOCKS: two names of one package whose words are the same in another order (PruneSweep and SweepPrune,
  prune_sweep.py and sweep_prune.py). RULE 2, WARNS, new files only: a new type named for an action with at most one public def.
The frozen naming rows -- a forbidden suffix (Impl, Manager, ...), an abbreviation -- are design_check.py's.

  naming_lint.py check [--root DIR] [--range A..B ...] [--languages scala,py,js]"""
from __future__ import annotations

import os
import sys
from typing import List

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.join(ROOT, "scripts", "ratchets_lib"))
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import naming_lint  # noqa: E402


def main(argv: List[str]) -> int:
    return naming_lint.main(argv)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
