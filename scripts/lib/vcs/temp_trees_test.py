"""The sweep of temporary worktrees a killed tool left: which are abandoned, who is alive.
Run: python3 scripts/lib/vcs/temp_trees_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from vcs import temp_trees  # noqa: E402

PORCELAIN = ("worktree /w/movies\nHEAD a\nbranch refs/heads/main\n\n"
             "worktree /T/run.dead/before\nHEAD b\ndetached\n\n"
             "worktree /T/run.live/before\nHEAD c\ndetached\n\n"
             "worktree /w/other/before\nHEAD d\ndetached\n")


def claims(tree: str) -> bool:
    return tree.startswith("/T/run.")


class TempTreesTest(unittest.TestCase):
    def test_only_a_claimed_tree_with_no_live_owner_is_abandoned(self) -> None:
        self.assertEqual(["/T/run.dead/before"], temp_trees.abandoned_trees(PORCELAIN, claims, lambda tmp: tmp == "/T/run.live"))
        self.assertEqual([], temp_trees.abandoned_trees(PORCELAIN, claims, lambda tmp: True))

    def test_sweep_discards_each_abandoned_tree_then_prunes(self) -> None:
        said: List[str] = []
        temp_trees.sweep(PORCELAIN, claims, lambda tmp: False, lambda tree: said.append(tree), lambda: said.append("prune"))
        self.assertEqual(["/T/run.dead/before", "/T/run.live/before", "prune"], said)

    def test_a_live_pid_lives_and_a_finished_one_or_none_does_not(self) -> None:
        self.assertTrue(temp_trees.pid_alive(f"{os.getpid()}\n"))
        done = subprocess.Popen(["true"])
        done.wait()
        self.assertFalse(temp_trees.pid_alive(str(done.pid)))
        self.assertFalse(temp_trees.pid_alive(""))


if __name__ == "__main__":
    unittest.main()
