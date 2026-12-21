#!/usr/bin/env python3
"""scripts/gitops_specs.py's pure decisions: the worktree command, the locations and a failed git as a refusal."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gitops_specs  # noqa: E402
from tool_process import Captured  # noqa: E402


class WorktreeArgsTest(unittest.TestCase):
    def test_a_laid_worktree_is_checked_out_at_origin_main(self) -> None:
        self.assertEqual(["-C", "/c", "checkout", "--quiet", "--detach", "origin/main"], gitops_specs.worktree_args(True, "/m", "/c"))

    def test_an_absent_one_is_added_from_the_movies_checkout(self) -> None:
        self.assertEqual(["-C", "/m", "worktree", "add", "--quiet", "--detach", "/c", "origin/main"],
                         gitops_specs.worktree_args(False, "/m", "/c"))


class LocationsTest(unittest.TestCase):
    def test_the_variables_win_over_the_home_defaults(self) -> None:
        self.assertEqual(("/a", "/b"), gitops_specs.locations({"KINOWO_MOVIES_REPO": "/a", "KINOWO_GITOPS_CHECK_WORKTREE": "/b"}))
        self.assertEqual(("/h/projects/movies", "/h/projects/movies-gitops-check"), gitops_specs.locations({"HOME": "/h"}))


class RefusalTest(unittest.TestCase):
    def test_a_failed_command_is_a_refusal_with_the_message_and_code(self) -> None:
        refused = gitops_specs.refusal_of(Captured(5, "", ""), "why", 2)
        self.assertEqual((str(refused), refused.code if refused else None), ("why", 2))

    def test_a_successful_one_is_none(self) -> None:
        self.assertIsNone(gitops_specs.refusal_of(Captured(0, "", ""), "why", 2))


if __name__ == "__main__":
    unittest.main()
