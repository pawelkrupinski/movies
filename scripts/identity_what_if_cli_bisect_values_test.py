#!/usr/bin/env python3
"""The pure decisions of the what-if's snapshot, its --bisect range and the pure-move check
(identity_what_if_cli_bisect.py, identity_what_if_cli_verdict.py)."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_cli_bisect as bisect  # noqa: E402
import identity_what_if_cli_verdict as verdict  # noqa: E402
import tool_process  # noqa: E402


class SnapshotTest(unittest.TestCase):
    def test_the_asked_moment_beats_the_cached_one_which_beats_now(self) -> None:
        self.assertEqual("asked", bisect.chosen_snapshot("asked", "cached", "now"))
        self.assertEqual("cached", bisect.chosen_snapshot("", "cached", "now"))
        self.assertEqual("now", bisect.chosen_snapshot("", "", "now"))


class BisectRangeTest(unittest.TestCase):
    def test_the_range_starts_at_good_and_drops_blank_lines(self) -> None:
        self.assertEqual(["g", "a", "b"], bisect.commits_between("g", "a\nb\n"))
        self.assertEqual(["g"], bisect.commits_between("g", ""))

    def test_the_heading_names_the_range_and_the_listing_only_when_one_is_asked(self) -> None:
        commits = ["g" * 14, "a", "b"]
        plain = bisect.bisect_heading("uk", commits, "b" * 14, "2026-12-01T10:00:00Z", "")
        self.assertEqual(f"uk bisect: 3 commit(s) from {'g' * 12} to {'b' * 12} at 2026-12-01T10:00:00Z", plain)
        self.assertTrue(bisect.bisect_heading("uk", commits, "b", "s", "Venue|Title").endswith(", listing Venue|Title"))


class PureMoveTest(unittest.TestCase):
    def test_a_bisect_or_an_already_asked_run_skips_the_check(self) -> None:
        self.assertTrue(verdict.skips_pure_move("good", ""))
        self.assertTrue(verdict.skips_pure_move("", "1"))
        self.assertFalse(verdict.skips_pure_move("", ""))

    def test_a_command_that_failed_gives_no_text(self) -> None:
        self.assertEqual("name", verdict.succeeded_text(tool_process.Captured(0, "name\n", "")))
        self.assertEqual("", verdict.succeeded_text(tool_process.Captured(1, "name\n", "")))


if __name__ == "__main__":
    unittest.main()
