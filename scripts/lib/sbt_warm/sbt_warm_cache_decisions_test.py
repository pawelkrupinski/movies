"""What sbt-warm's seeding and shared build cache decide from what they read (sbt_warm_cache): what a seed copies,
whether a build is worth publishing, which cache directories go, which worktrees are seed sources -- no file, no git.
The black-box cases (scripts/sbt_warm_cache_test.py) run the copies themselves.
Run: python3 scripts/lib/sbt_warm/sbt_warm_cache_decisions_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from sbt_warm.sbt_warm_cache import aged_minutes, pruned, unbuilt_of, worktrees_of, worth_publishing  # noqa: E402


class SeedTest(unittest.TestCase):
    def test_a_seed_copies_the_unbuilt_project_and_modules_in_order(self) -> None:
        self.assertEqual(["project/target", "project/project/target", "web"],
                         unbuilt_of(False, {"common": True, "web": False}))
        self.assertEqual([], unbuilt_of(True, {"common": True}))

    def test_the_seed_sources_are_the_worktrees_git_lists(self) -> None:
        porcelain = "worktree /a\nHEAD 1\nbranch refs/heads/main\n\nworktree /b c\nHEAD 2\ndetached\n"
        self.assertEqual(["/a", "/b c"], worktrees_of(porcelain))


class PublishTest(unittest.TestCase):
    def test_only_a_build_with_more_configurations_than_the_entry_is_published(self) -> None:
        self.assertTrue(worth_publishing(3, 2))
        self.assertFalse(worth_publishing(2, 2))
        self.assertFalse(worth_publishing(0, 0))


class PruneTest(unittest.TestCase):
    def test_retired_entries_go_after_10_minutes_part_copies_after_an_hour_entries_never_by_age(self) -> None:
        self.assertEqual((10, 60, None), (aged_minutes("abc.retired-1-2"), aged_minutes("abc.part-7"), aged_minutes("abc")))

    def test_the_aged_and_the_entries_past_the_newest_kept_go(self) -> None:
        ages = {"old": 300.0, "new": 10.0, "mid": 100.0, "x.retired-1-2": 601.0, "y.retired-1-2": 599.0,
                "z.part-3": 3601.0, "w.part-4": 3599.0}
        self.assertEqual(["x.retired-1-2", "z.part-3", "old"], pruned(ages, 2))
        self.assertEqual(["x.retired-1-2", "z.part-3"], pruned(ages, 8))


if __name__ == "__main__":
    unittest.main()
