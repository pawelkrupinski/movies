"""touched_tree.py's decisions, over values: what closing a tree removes and when the caller's build seeds the first compile.
Run: python3 scripts/lib/code_tools/touched_tree_test.py"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import tempfile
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


class TicketedSbtTest(unittest.TestCase):
    """`touched_tree.py sbt <dir> <log> <command>...` (what a governor ticket runs): the real script as a child process."""

    def test_the_stand_in_sbt_runs_in_the_directory_with_its_output_in_the_log_and_its_status_returned(self) -> None:
        with tempfile.TemporaryDirectory() as work:
            stub = os.path.join(work, "sbt-stub")
            with open(stub, "w") as f:
                f.write('#!/bin/sh\npwd -P\necho "args: $*"\nexit 3\n')
            os.chmod(stub, 0o755)
            log = os.path.join(work, "sbt.log")
            tool = os.path.join(os.path.dirname(os.path.abspath(__file__)), "touched_tree.py")
            done = subprocess.run([sys.executable, "-B", tool, "sbt", work, log, "compile", "test"],
                                  env={**os.environ, "KINOWO_TOUCHED_SBT": stub}, capture_output=True, check=False)
            with open(log) as f:
                text = f.read()
        self.assertEqual(3, done.returncode)
        self.assertEqual([os.path.realpath(work), "args: compile test"], text.splitlines())

    def test_sbt_ended_by_a_signal_ends_the_tool_by_the_same_signal(self) -> None:
        with tempfile.TemporaryDirectory() as work:
            stub = os.path.join(work, "sbt-stub")
            with open(stub, "w") as f:
                f.write('#!/bin/sh\nkill -KILL $$\n')
            os.chmod(stub, 0o755)
            tool = os.path.join(os.path.dirname(os.path.abspath(__file__)), "touched_tree.py")
            done = subprocess.run([sys.executable, "-B", tool, "sbt", work, os.path.join(work, "sbt.log"), "compile"],
                                  env={**os.environ, "KINOWO_TOUCHED_SBT": stub}, capture_output=True, check=False)
        self.assertEqual(-signal.SIGKILL, done.returncode)


if __name__ == "__main__":
    unittest.main()
