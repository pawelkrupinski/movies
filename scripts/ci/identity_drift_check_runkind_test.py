#!/usr/bin/env python3
"""identity_drift_check.py's decisions over the row's environment: the explorer or the gate, the second replay, and the green head
main keeps as the base of what follows (the black-box run is identity_drift_check_test.py)."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import identity_drift_check as check  # noqa: E402


class RunKindTest(unittest.TestCase):
    def test_the_explorer_runs_only_when_drift_explore_is_set_and_not_empty(self) -> None:
        self.assertTrue(check.exploring({"DRIFT_EXPLORE": "1"}))
        self.assertFalse(check.exploring({"DRIFT_EXPLORE": ""}))
        self.assertFalse(check.exploring({}))

    def test_the_head_is_replayed_twice_only_for_true(self) -> None:
        self.assertTrue(check.replays_twice({"DRIFT_TWICE": "true"}))
        self.assertFalse(check.replays_twice({"DRIFT_TWICE": "yes"}))
        self.assertFalse(check.replays_twice({}))

    def test_only_a_clean_head_on_main_is_kept_green(self) -> None:
        main = {"GITHUB_REF": "refs/heads/main"}
        self.assertTrue(check.keeps_green(0, main))
        self.assertFalse(check.keeps_green(1, main))
        self.assertFalse(check.keeps_green(0, {"GITHUB_REF": "refs/heads/x"}))
        self.assertFalse(check.keeps_green(0, {}))


if __name__ == "__main__":
    unittest.main()
