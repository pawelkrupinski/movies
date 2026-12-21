#!/usr/bin/env python3
"""scripts/identity_impact_check_modes.py's `hook_verdict`: how the hook's plan compares with this tool's."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, os.path.join(HERE, "ci"))
sys.path.insert(0, HERE)
import identity_impact_check_modes as modes  # noqa: E402


class HookVerdictTest(unittest.TestCase):
    def test_no_summary_means_the_hook_ran_no_area(self) -> None:
        self.assertEqual("NO AREA", modes.hook_verdict(None, True))

    def test_a_summary_saying_no_selection_is_no_selection(self) -> None:
        self.assertEqual("NO SELECTION", modes.hook_verdict("no test-impact selection (x)", False))

    def test_equal_classes_agree_and_others_disagree(self) -> None:
        self.assertEqual("AGREES", modes.hook_verdict("3 classes", True))
        self.assertEqual("DISAGREES", modes.hook_verdict("3 classes", False))


class HookSaidTest(unittest.TestCase):
    def test_no_summary_is_said_as_no_area(self) -> None:
        self.assertEqual(modes.NO_AREA, modes.hook_said(None))

    def test_a_summary_is_cut_at_160_characters(self) -> None:
        self.assertEqual("3 classes", modes.hook_said("3 classes"))
        self.assertEqual("x" * 160, modes.hook_said("x" * 200))


if __name__ == "__main__":
    unittest.main()
