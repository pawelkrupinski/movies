"""touched_tree.py's decisions, over values: what closing a tree removes and when the caller's build seeds the first compile.
Run: python3 scripts/lib/code_tools/touched_tree_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from code_tools.touched_tree import Closing, build_seed, closing  # noqa: E402


class ClosingTest(unittest.TestCase):
    def test_a_made_worktree_has_its_sbt_server_stopped_before_it_goes(self) -> None:
        self.assertEqual(Closing(True, True, False), closing("/t", True, None, False, ""))

    def test_a_stand_in_sbt_has_no_server_to_stop(self) -> None:
        self.assertEqual(Closing(False, True, False), closing("/t", True, "/stub", False, ""))

    def test_a_worktree_never_made_or_already_gone_is_left_alone(self) -> None:
        self.assertEqual(Closing(False, False, False), closing("", True, None, False, ""))
        self.assertEqual(Closing(False, False, False), closing("/t", False, None, False, ""))

    def test_only_a_temporary_work_directory_is_removed(self) -> None:
        self.assertTrue(closing("", False, None, True, "/out").remove_out)
        self.assertFalse(closing("", False, None, False, "/out").remove_out)
        self.assertFalse(closing("", False, None, True, "").remove_out)


class SeedTest(unittest.TestCase):
    def test_the_callers_build_seeds_when_it_is_at_the_head_and_none_is_named(self) -> None:
        self.assertEqual("/repo", build_seed(None, "abc", "abc", "/repo"))

    def test_a_named_seed_or_another_head_leaves_sbt_warms_own_choice(self) -> None:
        self.assertIsNone(build_seed("/named", "abc", "abc", "/repo"))
        self.assertIsNone(build_seed(None, "abc", "def", "/repo"))
        self.assertIsNone(build_seed(None, None, "def", "/repo"))


if __name__ == "__main__":
    unittest.main()
