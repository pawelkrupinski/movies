#!/usr/bin/env python3
"""The pure decisions of identity_what_if_cli_sides.py: whole and fresh snapshots, answers counts, the lock's poll."""
from __future__ import annotations

import datetime
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_cli_sides_values as v  # noqa: E402

NOW = datetime.datetime(2026, 12, 10, 12, 0, tzinfo=datetime.timezone.utc)
HOUR = datetime.timedelta(hours=1)


class SidesValuesTest(unittest.TestCase):
    def test_a_side_is_whole_with_prod_and_with_final_when_asked(self) -> None:
        self.assertTrue(v.is_complete({"prod.tsv"}, False))
        self.assertFalse(v.is_complete({"prod.tsv"}, True))
        self.assertTrue(v.is_complete({"prod.tsv", "final.tsv"}, True))
        self.assertFalse(v.is_complete({"final.tsv"}, False))

    def test_the_freshest_whole_snapshot_within_the_window_wins(self) -> None:
        kept = {"2026-12-10T11:30:00Z": {"prod.tsv"}, "2026-12-10T11:50:00Z": {"prod.tsv"},
                "2026-12-10T11:55:00Z": set(), "2026-12-10T11:40:00Z.part-1-2": {"prod.tsv"},
                "2026-12-09T01:00:00Z": {"prod.tsv"}}
        self.assertEqual("2026-12-10T11:50:00Z", v.freshest(kept, False, NOW, HOUR))
        self.assertEqual("", v.freshest(kept, True, NOW, HOUR))
        self.assertEqual("", v.freshest({}, False, NOW, HOUR))

    def test_a_name_that_is_no_moment_is_none_within(self) -> None:
        self.assertFalse(v.within("x.lock", NOW, HOUR))
        self.assertFalse(v.within("2026-12-10T11:50:00", NOW, HOUR))

    def test_the_first_matching_line_gives_the_count_and_none_gives_zero(self) -> None:
        self.assertEqual(7, v.matched(r".*; ([0-9]+) failed\).*", "3 live request(s) (x; 7 failed) ok"))
        self.assertEqual(0, v.matched(r"^([0-9]+) live request.*", "nothing"))

    def test_a_dead_holders_lock_is_broken_before_anything_else(self) -> None:
        self.assertEqual((v.LockStep.BREAK, False), v.lock_step(True, 9999, 10, False))

    def test_a_wait_past_the_bound_gives_up(self) -> None:
        self.assertEqual((v.LockStep.GIVE_UP, True), v.lock_step(False, 10, 10, True))

    def test_the_first_wait_says_so_and_later_ones_do_not(self) -> None:
        self.assertEqual((v.LockStep.SAY_AND_WAIT, True), v.lock_step(False, 1, 10, False))
        self.assertEqual((v.LockStep.WAIT, True), v.lock_step(False, 1, 10, True))


if __name__ == "__main__":
    unittest.main()
