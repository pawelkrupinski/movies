"""Where the pre-push hook runs, decided over what it read (pre_push_tree, pre_push_run): whether the checks need a
temporary checkout, the working directory lsof names, the remote the squash guard names, and what the hook says when
core.hooksPath moved -- no git, no process.
Run: python3 scripts/lib/pre_push_hook/pre_push_tree_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from vcs.temp_trees import abandoned_trees  # noqa: E402
from pre_push_hook.pre_push_steps import long_run_note, remote_and_url  # noqa: E402
from pre_push_hook.pre_push_run import placed_state, sbt_requested  # noqa: E402
from pre_push_hook.pre_push_tree import (cwd_of, first_working_in, hooks_path_moved, is_hook_tree, isolation_of,  # noqa: E402
                                         sbt_to_find, works_in)

HEAD = "0123456789abcdef"


class IsolationTest(unittest.TestCase):
    def test_a_checkout_not_at_the_pushed_commit_needs_a_temporary_one(self) -> None:
        self.assertEqual(("the working tree is not 012345678", False), isolation_of(HEAD, False, None, False))

    def test_a_checkout_at_the_commit_with_no_live_sbt_runs_in_place(self) -> None:
        self.assertEqual(("", False), isolation_of(HEAD, True, None, False))

    def test_its_own_kept_server_runs_the_sbt_check_warm(self) -> None:
        self.assertEqual(("", True), isolation_of(HEAD, True, 42, True))

    def test_any_other_live_sbt_sharing_target_needs_a_temporary_checkout(self) -> None:
        self.assertEqual(("a live sbt (pid 42) shares this checkout's target/", False), isolation_of(HEAD, True, 42, False))


class LiveSbtTest(unittest.TestCase):
    def test_the_first_jvm_working_in_the_checkout_is_taken_and_later_ones_are_not_asked(self) -> None:
        asked = []

        def jvms():
            for pid, cwd in (("4", "/other"), ("7", os.path.realpath("/tmp")), ("9", "/never")):
                asked.append(pid)
                yield pid, cwd
        self.assertEqual(7, first_working_in(os.path.realpath("/tmp"), jvms()))
        self.assertEqual(["4", "7"], asked)
        self.assertIsNone(first_working_in("/x", [("4", "/other"), ("5", "")]))

    def test_a_live_sbt_is_looked_for_only_in_place_and_when_sbt_is_asked(self) -> None:
        self.assertEqual([True, False, False, False], [sbt_to_find(True, True), sbt_to_find(True, False),
                                                      sbt_to_find(False, True), sbt_to_find(False, False)])


class AbandonedTreesTest(unittest.TestCase):
    PORCELAIN = ("worktree /w/movies\nHEAD aaa\nbranch refs/heads/main\n\n"
                 "worktree /T/tmp.dead/tree\nHEAD bbb\ndetached\n\n"
                 "worktree /T/tmp.live/tree\nHEAD ccc\ndetached\n\n"
                 "worktree /w/wt/tree\nHEAD ddd\ndetached\n")

    def test_a_run_killed_without_cleanup_leaves_a_tree_the_next_run_removes(self) -> None:
        self.assertEqual(["/T/tmp.dead/tree"], abandoned_trees(self.PORCELAIN, is_hook_tree, lambda tmp: tmp == "/T/tmp.live"))

    def test_no_tree_of_a_live_run_and_no_other_worktree_is_touched(self) -> None:
        self.assertEqual([], abandoned_trees(self.PORCELAIN, is_hook_tree, lambda tmp: True))


class LsofTest(unittest.TestCase):
    def test_the_cwd_record_names_the_directory(self) -> None:
        self.assertEqual("/work/movies", cwd_of("p42\nfcwd\nn/work/movies\n"))
        self.assertEqual("", cwd_of("p42\n"))

    def test_no_directory_is_no_checkout(self) -> None:
        self.assertFalse(works_in("", os.path.realpath(".")))
        self.assertTrue(works_in(".", os.path.realpath(".")))


class HooksPathTest(unittest.TestCase):
    def test_a_move_names_the_processes_that_may_have_made_it(self) -> None:
        table = ["  PID  PPID COMMAND", "  10     1 git config core.hooksPath /x", "  11    10 grep hooksPath",
                 "  12     1 scripts/install-hooks.sh", "  13     1 sleep 5"]
        said = hooks_path_moved("scripts/hooks", "/x", table)
        self.assertTrue(said.startswith('\033[31m! pre-push\033[0m core.hooksPath moved from "scripts/hooks" to "/x"'))
        self.assertTrue(said.endswith("Candidates:\n  10     1 git config core.hooksPath /x\n"
                                      "  12     1 scripts/install-hooks.sh\n"))


class RemoteTest(unittest.TestCase):
    def test_the_squash_guard_names_the_remote_and_url_git_hands_the_hook(self) -> None:
        self.assertEqual(["fork", "git@x:y"], remote_and_url(["fork", "git@x:y"]))
        self.assertEqual(["fork", ""], remote_and_url(["fork"]))
        self.assertEqual(["origin", ""], remote_and_url([]))


class LongRunTest(unittest.TestCase):
    def test_a_long_push_hook_tells_how_to_retry_naming_the_remote(self) -> None:
        note = long_run_note(["fork", "git@x:y"], 400, 300)
        self.assertIn("this hook ran 400s with the push's connection open", note)
        self.assertIn("scripts/hooks/pre-push --range fork/main..HEAD", note)
        self.assertIn("--range <remote>/main..HEAD", long_run_note([], 300, 300))

    def test_a_quick_run_and_a_dry_run_say_nothing(self) -> None:
        self.assertEqual("", long_run_note(["fork"], 299, 300))
        self.assertEqual("", long_run_note(["--range", "a..b"], 900, 300))
        self.assertEqual("", long_run_note(["--checks-only"], 900, 300))


class PlacedStateTest(unittest.TestCase):
    def test_sbt_is_requested_by_either_sbt_check_unless_skipped(self) -> None:
        self.assertTrue(sbt_requested(["lint", "identity"], False))
        self.assertFalse(sbt_requested(["lint", "identity"], True))
        self.assertFalse(sbt_requested(["lint"], False))

    def test_the_identity_area_runs_through_the_kept_client_in_place_or_when_isolation_says_so(self) -> None:
        self.assertEqual({"area_tests": "identity ", "sbt_client": "1"}, placed_state(["identity"], "", False))
        self.assertEqual({"area_tests": "identity ", "sbt_client": "0"}, placed_state(["identity"], "stale", False))
        self.assertEqual({"area_tests": "", "sbt_client": "1"}, placed_state(["sbt"], "stale", True))
        self.assertEqual({"area_tests": "", "sbt_client": "0"}, placed_state(["sbt"], "", False))


if __name__ == "__main__":
    unittest.main()
