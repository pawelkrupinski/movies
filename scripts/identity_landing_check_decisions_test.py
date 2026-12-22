#!/usr/bin/env python3
"""The pure decisions of scripts/identity_landing_check.py: stderr passed on, the e2e groups, a stale working tree."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_landing_check as c  # noqa: E402


class ScriptAnswerTest(unittest.TestCase):
    def test_stderr_is_passed_on_unless_quiet(self) -> None:
        self.assertEqual("warn\n", c.passed_on("warn\n", False))
        self.assertEqual("", c.passed_on("warn\n", True))


class GroupsTest(unittest.TestCase):
    def test_the_e2e_rows_run_when_main_s_scope_says_true_or_cannot_be_read(self) -> None:
        self.assertTrue(c.e2e_wanted("true\n"))
        self.assertTrue(c.e2e_wanted(None))
        self.assertFalse(c.e2e_wanted("false\n"))

    def test_the_spec_groups_add_the_e2e_ones_only_when_wanted(self) -> None:
        self.assertEqual(c.GROUPS + c.E2E_GROUPS, c.spec_groups(True))
        self.assertEqual(list(c.GROUPS), c.spec_groups(False))


class WorkingTreeTest(unittest.TestCase):
    def test_local_specs_need_the_working_tree_at_the_commit(self) -> None:
        said = c.stale_working_tree(c.Options(local=True), lambda: "aaaaaaaaaaaa", "bbbbbbbbbbbb")
        self.assertEqual("--local tests the working tree: check out bbbbbbbbb first (or run on CI, without --local)", said)

    def test_no_complaint_at_the_commit_off_local_or_without_specs(self) -> None:
        self.assertIsNone(c.stale_working_tree(c.Options(local=True), lambda: "b", "b"))
        self.assertIsNone(c.stale_working_tree(c.Options(), lambda: "a", "b"))
        self.assertIsNone(c.stale_working_tree(c.Options(local=True, specs=False), lambda: "a", "b"))

    def test_the_working_tree_is_asked_its_commit_only_for_local_specs(self) -> None:
        asked = []

        def head() -> str:
            asked.append("HEAD")
            return "a"
        c.stale_working_tree(c.Options(), head, "b")
        c.stale_working_tree(c.Options(local=True, specs=False), head, "b")
        self.assertEqual([], asked)
        c.stale_working_tree(c.Options(local=True), head, "b")
        self.assertEqual(["HEAD"], asked)


class GroupInvocationTest(unittest.TestCase):
    def test_the_it_group_runs_through_its_script_in_the_top_the_others_in_sbt_warm(self) -> None:
        argv, cwd = c.local_invocation("it", "itRest/test", "/repo")
        self.assertEqual((os.path.basename(argv[0]), argv[1:], cwd), ("it-local.sh", ["itRest/test"], "/repo"))
        argv, cwd = c.local_invocation("unit", "testUnit", "/repo")
        self.assertEqual((os.path.basename(argv[0]), argv[1:], cwd), ("sbt-warm", ["testUnit"], None))


if __name__ == "__main__":
    unittest.main()
