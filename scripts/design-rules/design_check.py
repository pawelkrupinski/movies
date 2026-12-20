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
import os
import sys
from typing import List

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # the entry beside it, under `python3 -I` too
import design_entry  # noqa: E402


def main(argv: List[str]) -> int:
    return design_entry.main("design_check", argv)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
