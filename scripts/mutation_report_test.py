#!/usr/bin/env python3
"""scripts/mutation-report over a recording runner and in-memory files: Stryker over every source of the module (its
base directory the root, every spec, -Werror dropped), then `session clear` with the shared build cache's publishing
off; a source the log says cannot be emitted once mutated is left out and the run tried again, a bounded number of
times; the newest report.json under target/stryker4s-report is counted by status; a failed run exits 1.
Run: python3 scripts/mutation_report_test.py"""
from __future__ import annotations

import contextlib
import io
import json
import os
import sys
import unittest
from typing import List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mutation_report  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402

TOO_LARGE = ("[error] Error while emitting /w/target/stryker4s-123/base/src/main/scala/tools/TextLanguage.scala\n"
             "[error] Method too large: tools/TextLanguage$.<clinit> ()V\n")


def report(*statuses: str) -> str:
    return json.dumps({"files": {"a.scala": {"mutants": [{"status": s} for s in statuses]}}})


class Scripted(RecordingRunner):
    """Stryker runs failing with `logs` in turn (then passing); `session clear` always passes."""

    def __init__(self, files: Files, logs: Sequence[str]) -> None:
        super().__init__()
        self.files, self.logs = files, list(logs)

    def ran(self, command: Command) -> int:
        if "session clear" in command.argv:
            return 0
        if not self.logs:
            return 0
        self.files.write_text("/log", self.logs.pop(0))
        return 1

    def stryker_runs(self) -> List[List[str]]:
        return [list(c.argv) for c in self.commands if "session clear" not in c.argv]


class MutationReportTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def run_tool(self, runner: RecordingRunner) -> "tuple[int, List[str]]":
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            code = mutation_report.main(["base", "--sbt", "sbt", "--log", "/log"], self.files, runner)
        return code, out.getvalue().splitlines()

    def test_the_whole_module_is_mutated_under_all_its_specs_then_the_session_is_cleared(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner)[0], 0)
        argv = runner.stryker_runs()[0]
        self.assertIn('set base/strykerMutate := Seq("base/src/main/scala/**/*.scala")', argv)
        self.assertIn("set base/strykerTestFilter := Seq()", argv)
        self.assertIn("set base/strykerBaseDir := (LocalRootProject / baseDirectory).value", argv)
        self.assertEqual(argv[-1], "base/stryker")
        self.assertEqual(list(runner.commands[-1].argv), ["sbt", "session clear"])
        self.assertTrue(all(c.env.get("KINOWO_SBT_CACHE_PUBLISH") == "0" for c in runner.commands))

    def test_the_newest_report_is_counted_by_status(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        self.files.write_text("target/stryker4s-report/2026-12-08/report.json", report("Killed", "Survived", "Killed"))
        code, lines = self.run_tool(Scripted(self.files, []))
        self.assertEqual(code, 0)
        self.assertEqual(lines[0], "report: /work/target/stryker4s-report/2026-12-08/report.json")
        self.assertEqual(lines[2:5], ["Killed\t2", "Survived\t1", "total\t3"])

    def test_a_source_that_cannot_be_emitted_is_left_out_and_the_run_tried_again(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [TOO_LARGE])
        code, lines = self.run_tool(runner)
        self.assertEqual(code, 0)
        retried = runner.stryker_runs()[1]
        self.assertIn('set base/strykerMutate := Seq("base/src/main/scala/**/*.scala", '
                      '"!base/src/main/scala/tools/TextLanguage.scala")', retried)
        self.assertIn("left out: base/src/main/scala/tools/TextLanguage.scala", lines)

    def test_a_failure_naming_no_new_source_fails_at_once_and_retries_are_bounded(self) -> None:
        runner = Scripted(self.files, ["[error] some other failure\n"])
        self.assertEqual(self.run_tool(runner)[0], 1)
        self.assertEqual(len(runner.stryker_runs()), 1)
        self.assertIsNone(mutation_report.excluded_next(1, TOO_LARGE, [], 0))
        self.assertIsNone(mutation_report.excluded_next(0, TOO_LARGE, [], 5))

    def test_no_report_exits_1(self) -> None:
        self.assertEqual(self.run_tool(Scripted(self.files, []))[0], 1)


if __name__ == "__main__":
    unittest.main()
