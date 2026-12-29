#!/usr/bin/env python3
# Purpose: The hotspot report's entry: the shared ratchets library's churn x cognitive-complexity report over the production modules' sources
# THE HOTSPOT REPORT (scripts/hotspots; a report, not a gate -- CLAUDE.md, "Code quality ratchets"): where the production code is both
# complex and changing. The computation is the shared library's (`ratchets.hotspots`, vendor/ratchets); this entry only says where
# movies' production sources live (the `src/main` of every production module), and the library reads the rest of the CLI:
#
#   hotspots.py --files <files.tsv> [--since "90 days ago"] [--top 15] [--pairs 10] [--min-shared 5] [--max-commit-files 40]
#
# <files.tsv> is ratchets.quality.QualityReport's `--files` output: `path<TAB>lines<TAB>cognitive` a production source.
from __future__ import annotations

import os
import sys
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "ratchets_lib"))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import ratchets_path  # noqa: E402

ratchets_path.enable()
from code_tools.production_scala import PRODUCTION_MODULES  # noqa: E402
from ratchets import hotspots  # noqa: E402


def pathspecs() -> List[str]:
    """Where the production sources live, as git pathspecs."""
    return [flag for module in PRODUCTION_MODULES for flag in ("--pathspec", f"{module}/src/main")]


if __name__ == "__main__":
    sys.exit(hotspots.main([*sys.argv[1:], *pathspecs()]))
