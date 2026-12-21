#!/usr/bin/env python3
"""scripts/fleet_db_finish.py's `next_step`: look only, refuse an unsafe drop, or drop."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fleet_db_finish  # noqa: E402


class NextStepTest(unittest.TestCase):
    def test_without_drop_it_only_looks_whatever_the_table_says(self) -> None:
        self.assertTrue(fleet_db_finish.next_step(False, True).read_only)
        self.assertFalse(fleet_db_finish.next_step(False, False).refused)

    def test_drop_on_an_unsafe_table_is_refused(self) -> None:
        step = fleet_db_finish.next_step(True, False)
        self.assertEqual((False, True), (step.read_only, step.refused))

    def test_drop_on_a_safe_table_goes_ahead(self) -> None:
        step = fleet_db_finish.next_step(True, True)
        self.assertEqual((False, False), (step.read_only, step.refused))


if __name__ == "__main__":
    unittest.main()
