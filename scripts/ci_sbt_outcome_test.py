#!/usr/bin/env python3
"""scripts/ci_sbt.py's `outcome`: a run verdict becomes its line and exit status."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_sbt  # noqa: E402


class OutcomeTest(unittest.TestCase):
    def test_a_passing_run_says_passed_and_exits_0(self) -> None:
        self.assertEqual(("run 9: PASSED `sbt x`", 0), ci_sbt.outcome("pass", "9", "sbt x"))

    def test_a_failing_run_says_failed_and_exits_1(self) -> None:
        self.assertEqual(("run 9: FAILED `sbt x`", 1), ci_sbt.outcome("fail", "9", "sbt x"))

    def test_no_verdict_names_the_command_step_and_exits_2(self) -> None:
        self.assertEqual(("run 9: NO VERDICT: the command step is skipped (run cancelled)", 2),
                         ci_sbt.outcome("none skipped (run cancelled)", "9", "sbt x"))


if __name__ == "__main__":
    unittest.main()
