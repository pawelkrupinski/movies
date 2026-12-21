#!/usr/bin/env python3
"""The pure decisions of scripts/identity_landing_check.py: stderr passed on, what a script said, the drift and e2e groups, a stale working tree."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_landing_check as c  # noqa: E402
from tool_process import Captured  # noqa: E402


class ScriptAnswerTest(unittest.TestCase):
    def test_stderr_is_passed_on_unless_quiet(self) -> None:
        self.assertEqual("warn\n", c.passed_on("warn\n", False))
        self.assertEqual("", c.passed_on("warn\n", True))

    def test_stdout_counts_only_when_the_diff_and_the_script_both_succeeded(self) -> None:
        self.assertEqual("true\n", c.said_by(0, Captured(0, "true\n", "")))
        self.assertIsNone(c.said_by(1, Captured(0, "true\n", "")))
        self.assertIsNone(c.said_by(0, Captured(2, "true\n", "")))

    def test_the_drift_group_is_wanted_when_a_line_says_true(self) -> None:
        self.assertTrue(c.said_true("false\ntrue\n"))
        self.assertFalse(c.said_true("false\n"))
        self.assertFalse(c.said_true(None))


class GroupsTest(unittest.TestCase):
    def test_the_drift_group_waits_on_paths_only_when_asked_by_paths_and_not_a_full_measure(self) -> None:
        by_paths = c.Options(drift=c.DriftGroup.BY_PATHS)
        self.assertTrue(c.drift_by_paths(by_paths))
        self.assertFalse(c.drift_by_paths(c.Options(drift=c.DriftGroup.BY_PATHS, mode="full")))
        self.assertFalse(c.drift_by_paths(c.Options(drift=c.DriftGroup.ALWAYS)))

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

    def test_the_verdict_expects_the_spec_group_names_only_when_specs_were_asked(self) -> None:
        groups = c.spec_groups(False)
        self.assertEqual([name for name, _ in groups], c.spec_names(c.Options(), groups))
        self.assertIsNone(c.spec_names(c.Options(specs=False), groups))


class GroupInvocationTest(unittest.TestCase):
    def test_the_it_group_runs_through_its_script_in_the_top_the_others_in_sbt_warm(self) -> None:
        argv, cwd = c.local_invocation("it", "itRest/test", "/repo")
        self.assertEqual((os.path.basename(argv[0]), argv[1:], cwd), ("it-local.sh", ["itRest/test"], "/repo"))
        argv, cwd = c.local_invocation("unit", "testUnit", "/repo")
        self.assertEqual((os.path.basename(argv[0]), argv[1:], cwd), ("sbt-warm", ["testUnit"], None))


if __name__ == "__main__":
    unittest.main()
