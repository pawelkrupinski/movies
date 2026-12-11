"""scripts/sbt-tree-guard, black-box: a path new since the snapshot fails the check, naming it; a dirty checkout before
the run, an edit to a tracked file and a build output (target/) do not.
Run: python3 scripts/sbt_tree_guard_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402


class TreeGuardTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/sbt-tree-guard")

    def setUp(self) -> None:
        super().setUp()
        self.tree = self.repo("tree")
        self.write("tree/.gitignore", "target/\n")
        self.write("tree/tracked.txt", "a")
        self.write("tree/scripts/keep.py", "a")
        self.write("tree/infra/keep.yaml", "a")
        self.write("tree/test/resources/fixtures/kept.json", "{}")
        self.commit_tree(self.tree, "base")
        self.snap = self.path("snap.txt")

    def guard(self, mode: str):
        return self.run_tool(mode, self.snap, cwd=self.tree)

    def test_a_file_written_into_the_tree_after_the_snapshot_fails_the_check_naming_it(self) -> None:
        self.assertEqual(0, self.guard("snapshot").code)
        self.write("tree/test/resources/fixtures/capture.json", "{}")
        done = self.guard("check")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("    test/resources/fixtures/capture.json\n", done.stderr)

    def test_a_crash_dump_or_log_directory_at_the_root_fails_even_when_ignored(self) -> None:
        self.write("tree/.gitignore", "target/\nlogs/\n")
        self.commit_tree(self.tree, "ignore logs")
        self.assertEqual(0, self.guard("snapshot").code)
        self.write("tree/hs_err_pid1.log", "x")
        self.write("tree/logs/worker.log", "x")
        done = self.guard("check")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("    hs_err_pid1.log\n", done.stderr)
        self.assertIn("    logs/\n", done.stderr)

    def test_a_dirty_tree_before_edits_tracked_files_and_build_outputs_pass(self) -> None:
        self.write("tree/already-there.txt", "x")
        self.assertEqual(0, self.guard("snapshot").code)
        self.write("tree/tracked.txt", "edited")
        self.write("tree/target/classes/A.class", "x")
        # other writers beside the run: script tests' bytecode, the fetched GitOps tree (ignored paths)
        self.write("tree/.gitignore", "target/\n__pycache__/\ninfra/kubernetes/\n")
        self.write("tree/scripts/__pycache__/x.pyc", "x")
        self.write("tree/infra/kubernetes/a.yaml", "x")
        done = self.guard("check")
        self.assertEqual((0, ""), (done.code, done.stderr), done.output)
        self.assertTrue(os.path.exists(os.path.join(self.tree, "already-there.txt")))


if __name__ == "__main__":
    unittest.main()
