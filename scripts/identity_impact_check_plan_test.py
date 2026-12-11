#!/usr/bin/env python3
"""identity_impact_check_modes.parse_plan: the hook's identity plan file into its summary and its sbt lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
for sub in ("lib", "ci", ""):
    sys.path.insert(0, os.path.join(HERE, sub))
import identity_impact_check_modes as modes  # noqa: E402


class ParsePlanTest(unittest.TestCase):
    def test_the_first_hash_line_is_the_summary_and_the_rest_are_sbt_lines(self) -> None:
        text = "# narrowed to uk\n# second comment\nworker/testOnly A\n\nworker/testOnly B\n"
        self.assertEqual(("narrowed to uk", ["worker/testOnly A", "worker/testOnly B"]), modes.parse_plan(text))

    def test_a_plan_with_no_summary_has_an_empty_one(self) -> None:
        self.assertEqual(("", ["worker/testOnly A"]), modes.parse_plan("worker/testOnly A\n"))


if __name__ == "__main__":
    unittest.main()
