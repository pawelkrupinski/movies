"""What the pre-push gate says of a verdict it could not read or a red episode (pre_push_gate): words over values, no gh.
Run: python3 scripts/lib/pre_push_hook/pre_push_gate_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook.pre_push_gate import episode_note, unread_warning  # noqa: E402


class UnreadWarningTest(unittest.TestCase):
    def test_a_cut_off_gh_says_so_with_its_bound(self) -> None:
        self.assertEqual("gh did not answer Main's verdict within 15s (3 attempts): cut off",
                         unread_warning("Main", 124, "", 15, 3))

    def test_a_failed_gh_gives_its_first_error_line(self) -> None:
        self.assertEqual("could not read Main's verdict from gh (HTTP 502) in 3 attempts",
                         unread_warning("Main", 1, "HTTP 502\nretry later\n", 15, 3))


class EpisodeNoteTest(unittest.TestCase):
    def test_a_one_run_episode_says_nothing(self) -> None:
        self.assertEqual("", episode_note([]))
        self.assertEqual("", episode_note(["owner/repo/runs/9"]))

    def test_a_longer_episode_lists_its_runs_by_number(self) -> None:
        self.assertEqual("...its red episode since the last green: #7 #9 12 (a Fixes-Red: naming one failing the same way counts)",
                         episode_note(["owner/repo/runs/7", "x/9", "12"]))


if __name__ == "__main__":
    unittest.main()
