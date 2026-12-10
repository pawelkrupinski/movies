#!/usr/bin/env python3
"""The pure decisions of coupling_report_values.py."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import coupling_report_values as v  # noqa: E402


class CouplingReportValuesTest(unittest.TestCase):
    def test_a_simulation_file_picks_the_simulation_task_else_the_slack_one(self) -> None:
        self.assertEqual(("/o/simulation.md", "couplingSimulate m.tsv /o/simulation.md"), v.markdown_task("m.tsv", "/o"))
        self.assertEqual(("/o/slack.md", "couplingExemptionSlack /o/slack.md"), v.markdown_task("", "/o"))

    def test_the_split_check_names_each_piece_and_the_base_only_when_given(self) -> None:
        self.assertEqual(["split-check", "--current", "r", "--fanouts", "f", "--split", "X", "--into", "A", "--into", "B"],
                         v.split_check_args("r", "f", "X", ["A", "B"], ""))
        self.assertEqual(["--base", "main"], v.split_check_args("r", "f", "X", ["A"], "main")[-2:])


if __name__ == "__main__":
    unittest.main()
