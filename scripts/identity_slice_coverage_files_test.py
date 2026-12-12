#!/usr/bin/env python3
"""scripts/identity-slice-coverage's report and log reads over an in-memory checkout and a scripted runner (the whole
tool is black-box in identity_slice_coverage_test.py). Run: python3 scripts/identity_slice_coverage_files_test.py"""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import Callable

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import identity_slice_coverage  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402


class WritingRunner:
    """Runs the sbt command by `act`, which writes what the tool would (the report, the log) into the files."""

    def __init__(self, act: Callable[[Command], int]) -> None:
        self.act = act
        self.commands: "list[Command]" = []

    def run(self, command: Command) -> int:
        self.commands.append(command)
        return self.act(command)

    def capture(self, command: Command) -> Captured:
        raise AssertionError("coverage runs sbt, it captures nothing")


class CoverageFilesTest(unittest.TestCase):
    def coverage(self, files: Files, act: Callable[[Command], int]) -> "tuple[identity_slice_coverage.Coverage, WritingRunner]":
        runner = WritingRunner(act)
        return identity_slice_coverage.Coverage({"IDENTITY_SLICE_COVERAGE_SBT": "sbt"}, runner, ["--slices", "/s"], "/w",
                                                files), runner

    def test_a_report_with_the_tally_line_is_a_run_and_its_exit_status_is_the_verdict(self) -> None:
        files = Files.in_memory("/")

        def act(command: Command) -> int:
            files.write_text("/w/report", "identity-slice-coverage: 3 slice(s) replayed\n")
            return 1

        coverage, runner = self.coverage(files, act)
        self.assertEqual(1, coverage.run())
        self.assertIn("--report /w/report", runner.commands[0].argv[1])

    def test_no_tally_means_it_did_not_run_and_the_log_tail_is_said(self) -> None:
        files = Files.in_memory("/")

        def act(command: Command) -> int:
            files.write_text("/w/sbt.log", "compile error\n")
            return 1

        coverage, _ = self.coverage(files, act)
        said = io.StringIO()
        with contextlib.redirect_stderr(said):
            self.assertEqual(2, coverage.run())
        self.assertIn("compile error", said.getvalue())
        self.assertIn("did not run (sbt exit 1)", said.getvalue())
        self.assertEqual("", files.read_text("/w/report"))


if __name__ == "__main__":
    unittest.main()
