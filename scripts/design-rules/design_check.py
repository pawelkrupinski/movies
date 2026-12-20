#!/usr/bin/env python3
"""THE DESIGN RULES GATE (CLAUDE.md, "Design rules"): movies' entry to the shared library's gate (vendor/ratchets,
ratchets.design_check), which holds the Scala, Python, JS/TS, Swift and Kotlin modules to test/resources/design-baseline.tsv
by the same ratchet engine every quality ratchet uses. Everything movies-specific is a row of ratchets.tsv (the design-*
settings, the design-source and design-modules rows); the rules are test/resources/design-rules.tsv, the kept keys
test/resources/design-exemptions.tsv, the introductions test/resources/design-introductions.tsv.

  design_check.py check  [--root DIR] [--range A..B]... [--languages scala,py,js,swift,kotlin]
      the asked languages' rows held (each pre-push check holds its own); exit 1 on a violation, 2 on an error
  design_check.py update [--root DIR]                                     the baseline rewritten from the measure

The blocking permutation rule and the action-name warning are naming_lint.py's, over the same modules."""
from __future__ import annotations

import os
import sys
from typing import List

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.join(ROOT, "scripts", "ratchets_lib"))
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import design_check  # noqa: E402


def main(argv: List[str]) -> int:
    """The library's gate, with this repository as the default `--root` (the library's default is the working directory)."""
    return design_check.main(argv if "--root" in argv else [*argv, "--root", ROOT])


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
