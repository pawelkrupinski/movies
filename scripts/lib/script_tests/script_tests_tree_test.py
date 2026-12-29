"""What the tree attribution decides over values (script_tests_tree): which new paths can move aside, the order the
candidate tests run again, and the paths no test was found to make -- no test runs, no checkout is read.
Run: python3 scripts/lib/script_tests/script_tests_tree_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.select.script_tests_tree import Leftovers, Window, only_build_outputs, run_order  # noqa: E402

LEFT = Leftovers(["?? new.txt", "!! build/", " M tracked.py"])


class LeftoversTest(unittest.TestCase):
    def test_untracked_and_ignored_paths_move_aside_and_a_changed_tracked_one_does_not(self) -> None:
        self.assertEqual(["new.txt", "build/", "tracked.py"], LEFT.paths())
        self.assertEqual({"new.txt", "build/"}, LEFT.movable())

    def test_the_unclaimed_are_the_new_paths_no_test_made_with_their_candidates(self) -> None:
        left = Leftovers(list(LEFT.new), {1: ["?? new.txt"]})
        self.assertEqual([("!! build/", [2]), (" M tracked.py", [])],
                         left.unclaimed_among({"new.txt": [1], "build/": [2], "tracked.py": []}))


class RunOrderTest(unittest.TestCase):
    def test_each_candidate_runs_once_the_quickest_first_ties_by_index(self) -> None:
        windows = {1: Window(0, 5, 9), 2: Window(0, 5, 3), 3: Window(0, 5, 3)}
        self.assertEqual([2, 3, 1], run_order({"a": [1, 3], "b": [3, 2]}, windows))


class OnlyBuildOutputsTest(unittest.TestCase):
    def test_a_directory_whose_every_ignored_path_is_sbts_and_no_other(self) -> None:
        ignored = ["!! module/target/", "!! logs/", "!! mixed/run.log", "!! mixed/target/"]
        self.assertTrue(only_build_outputs("!! module/", ignored))
        for line in ("!! logs/", "!! mixed/", "!! unread/", "?? module/", "!! module"):
            self.assertFalse(only_build_outputs(line, ignored), line)


if __name__ == "__main__":
    unittest.main()
