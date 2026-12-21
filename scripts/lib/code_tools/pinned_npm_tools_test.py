#!/usr/bin/env python3
"""pinned_npm_tools.npm_ci on an in-memory disk and a recording runner: the manifests are copied into a build beside the
install, npm runs there, and the build is renamed into place (the install exists after one that won the race, too) -- or,
when npm fails, removed with NpmFailed saying where and what."""
from __future__ import annotations

import os
import sys
import unittest

LIB = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, LIB)
sys.path.insert(0, os.path.join(LIB, "processes"))
from code_tools import pinned_npm_tools  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

INSTALLED = "/cache/py-quality/abc"


class FailingNpm(tool_process.RecordingRunner):
    def captured(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(1, "", "boom\n")


class NpmCiTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.files.write_text("/src/package.json", "{}")
        self.files.write_text("/src/package-lock.json", "{}")

    def install(self, runner: tool_process.Runner) -> None:
        pinned_npm_tools.npm_ci("/src", ("package.json", "package-lock.json"), INSTALLED, capture=True, runner=runner, env={},
                                files=self.files)

    def test_the_manifests_are_installed_in_a_build_that_becomes_the_install(self) -> None:
        runner = tool_process.RecordingRunner()
        self.install(runner)
        self.assertEqual(["npm"], [c.argv[0] for c in runner.commands])
        self.assertEqual(["package-lock.json", "package.json"], self.files.list(INSTALLED))
        self.assertEqual(["abc"], self.files.list("/cache/py-quality"))

    def test_an_install_another_run_made_first_is_kept_and_the_build_removed(self) -> None:
        self.files.write_text(INSTALLED + "/node_modules/x", "kept")
        self.install(tool_process.RecordingRunner())
        self.assertEqual(["node_modules"], self.files.list(INSTALLED))
        self.assertEqual(["abc"], self.files.list("/cache/py-quality"))

    def test_a_failing_npm_leaves_no_build_and_says_where_and_what(self) -> None:
        with self.assertRaises(pinned_npm_tools.NpmFailed) as raised:
            self.install(FailingNpm())
        self.assertEqual("boom", raised.exception.said)
        self.assertTrue(raised.exception.build.startswith(INSTALLED + ".build."))
        self.assertEqual([], self.files.list("/cache/py-quality"))


class NpmCiStepsTest(unittest.TestCase):
    def test_a_failed_npm_ci_raises_with_the_end_of_its_stderr(self) -> None:
        pinned_npm_tools.require_installed(0, None, "/b")
        with self.assertRaises(pinned_npm_tools.NpmFailed):
            pinned_npm_tools.require_installed(1, "x" * 500, "/b")


if __name__ == "__main__":
    unittest.main()
