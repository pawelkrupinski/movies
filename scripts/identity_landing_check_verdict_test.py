#!/usr/bin/env python3
"""identity_landing_check_verdict.group_outcome: how a spec group's exit text and failing specs read."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_landing_check_verdict as verdict  # noqa: E402


class GroupOutcomeTest(unittest.TestCase):
    def test_exit_0_with_no_failure_passes_and_exit_2_with_none_could_not_run(self) -> None:
        self.assertEqual("passed", verdict.group_outcome("0", []))
        self.assertEqual("could-not-run", verdict.group_outcome("2", []))

    def test_a_named_failure_fails_whatever_the_exit_and_any_other_exit_fails(self) -> None:
        self.assertEqual("failed", verdict.group_outcome("0", ["Spec\ttest\tdetail"]))
        self.assertEqual("failed", verdict.group_outcome("2", ["Spec\ttest\tdetail"]))
        self.assertEqual("failed", verdict.group_outcome("1", []))


if __name__ == "__main__":
    unittest.main()
