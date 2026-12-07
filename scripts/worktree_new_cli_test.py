#!/usr/bin/env python3
"""scripts/worktree-new, black-box (cli_harness), and the pure decisions of scripts/worktree_place.py: a worktree
goes to <projects>/wt/<clone>-<name> through the symlink `wt` -> <volume>/worktrees when the volume is there, to the old
sibling path when it is not; the links are made once (idempotent) and never replace a directory; and git's REAL path of
the worktree and the symlinked one an agent uses name one place (same_place).
Run: python3 scripts/worktree_new_cli_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
import worktree_new_cli  # noqa: E402
import worktree_place  # noqa: E402

LINK = worktree_place.Link("/h/projects/wt", "/v/worktrees")


class PlacementTest(unittest.TestCase):
    def test_volume_mounted_goes_under_wt(self) -> None:
        self.assertEqual(worktree_place.placement("/h/projects/movies", "x", True), "/h/projects/wt/movies-x")

    def test_volume_absent_falls_back_to_the_sibling(self) -> None:
        self.assertEqual(worktree_place.placement("/h/projects/movies", "x", False), "/h/projects/movies-x")

    def test_link_steps(self) -> None:
        self.assertEqual(worktree_place.link_step(LINK, None, None), "create")
        self.assertEqual(worktree_place.link_step(LINK, "link", "/v/worktrees/"), "keep")
        self.assertEqual(worktree_place.link_step(LINK, "link", "/elsewhere"), "conflict")
        self.assertEqual(worktree_place.link_step(LINK, "directory", None), "conflict")


class VolumeOfTest(unittest.TestCase):
    def test_an_empty_variable_names_no_volume(self) -> None:
        self.assertEqual(worktree_new_cli.volume_of({"KINOWO_WT_VOLUME": ""}), worktree_place.VOLUME)
        self.assertEqual(worktree_new_cli.volume_of({}), worktree_place.VOLUME)
        self.assertEqual(worktree_new_cli.volume_of({"KINOWO_WT_VOLUME": "/v"}), "/v")


class WorktreeNewTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts", "worktree-new")

    def setUp(self) -> None:
        super().setUp()
        self.home = self.path("home")
        self.root = self.repo("home/projects/movies", "-b", "main")
        self.write("home/projects/movies/a.txt", "a")
        self.commit_tree(self.root, "base")
        self.git(self.root, "branch", "origin-main")  # stands for origin/main: --base names it
        self.volume = self.path("volume")

    def run_new(self, *args: str, volume: bool = True) -> cli_harness.Done:
        if volume:
            os.makedirs(self.volume, exist_ok=True)
        return self.run_tool(*args, "--base", "origin-main", cwd=self.root,
                             env={"HOME": self.home, "KINOWO_WT_VOLUME": self.volume})

    def test_worktree_on_the_volume_through_the_symlink(self) -> None:
        done = self.run_new("lane")
        self.assertEqual(done.code, 0, done.stderr)
        wt = os.path.join(self.home, "projects", "wt", "movies-lane")
        self.assertEqual(done.stdout.strip(), wt)
        self.assertTrue(os.path.islink(os.path.join(self.home, "projects", "wt")))
        self.assertTrue(os.path.isdir(os.path.join(self.volume, "worktrees", "movies-lane")))
        self.assertTrue(os.path.isdir(os.path.join(self.volume, "bin-wt")))
        self.assertTrue(os.path.islink(os.path.join(self.home, "bin-wt")))
        listed = self.git(self.root, "worktree", "list", "--porcelain")
        self.assertIn("worktree " + os.path.realpath(wt), listed)  # git stores the real path
        self.assertTrue(worktree_place.same_place(wt, os.path.join(self.volume, "worktrees", "movies-lane")))

    def test_ensure_twice_changes_nothing(self) -> None:
        self.assertEqual(self.run_new("--ensure").code, 0)
        done = self.run_new("--ensure")
        self.assertEqual((done.code, done.stderr), (0, ""))

    def test_a_real_directory_at_the_link_is_left_alone(self) -> None:
        os.makedirs(os.path.join(self.home, "projects", "wt"))
        done = self.run_new("--ensure")
        self.assertEqual(done.code, 0)
        self.assertIn("left alone", done.stderr)
        self.assertFalse(os.path.islink(os.path.join(self.home, "projects", "wt")))

    def test_no_volume_falls_back_to_the_sibling_and_says_so(self) -> None:
        done = self.run_new("lane", volume=False)
        self.assertEqual(done.code, 0, done.stderr)
        self.assertEqual(done.stdout.strip(), os.path.join(self.home, "projects", "movies-lane"))
        self.assertIn("not mounted", done.stderr)
        self.assertFalse(os.path.lexists(os.path.join(self.home, "projects", "wt")))


if __name__ == "__main__":
    unittest.main()
