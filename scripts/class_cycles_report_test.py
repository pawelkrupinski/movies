#!/usr/bin/env python3
"""scripts/class_cycles.py's `main` over the in-memory disk and a recording runner: the checkout guard and the one
sbt-warm task, no process started."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import class_cycles  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"A": "b"}


class Sbt(tool_process.RecordingRunner):
    """own-checkout answers `own`; sbt-warm writes the report named by its task (its third word) and says `said`."""

    def __init__(self, files: Files, own: int = 0, sbt: int = 0, report: str = "# cycles\n", said: str = "sbt said\n") -> None:
        super().__init__()
        self.files, self.own, self.sbt, self.report, self.said = files, own, sbt, report, said

    def ran(self, command: tool_process.Command) -> int:
        if os.path.basename(command.argv[0]) == "own-checkout":
            return self.own
        assert command.log is not None
        self.files.write_text(command.log, self.said)
        self.files.write_text(command.argv[1].split()[2], self.report)
        return self.sbt


class ClassCyclesReportTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def test_one_task_names_the_package_and_the_report_and_runs_in_the_root_with_the_given_environment(self) -> None:
        runner = Sbt(self.files)
        self.assertEqual(0, class_cycles.main(["services.x", "--out", "/work/kept.md"], self.files, runner, ENV))
        sbt = runner.commands[1]
        self.assertEqual(class_cycles.ROOT, sbt.cwd)
        self.assertEqual(ENV, sbt.env)
        self.assertTrue(sbt.argv[1].startswith("couplingClassCycles services.x /"), sbt.argv)
        self.assertEqual("# cycles\n", self.files.read_text("/work/kept.md"))

    def test_another_checkout_is_exit_2_and_no_task_runs(self) -> None:
        runner = Sbt(self.files, own=1)
        self.assertEqual(2, class_cycles.main(["p"], self.files, runner, ENV))
        self.assertEqual(1, len(runner.commands))

    def test_a_failed_task_is_exit_2(self) -> None:
        self.assertEqual(2, class_cycles.main(["p"], self.files, Sbt(self.files, sbt=1), ENV))

    def test_a_silent_task_is_exit_2(self) -> None:
        self.assertEqual(2, class_cycles.main(["p"], self.files, Sbt(self.files, report=""), ENV))


if __name__ == "__main__":
    unittest.main()
