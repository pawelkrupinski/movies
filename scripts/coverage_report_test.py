#!/usr/bin/env python3
"""scripts/coverage-report over a recording runner and in-memory files: coverage is turned on in the asked modules only,
generated sources left out, their specs run, each report and the aggregate written in ONE sbt call, then `session
clear` (also after a failure) with the shared build cache's publishing off; the summary reads scoverage's default
report paths; a failed sbt exits 1. Run: python3 scripts/coverage_report_test.py"""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import coverage_report  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402


def xml(statements: int, invoked: int) -> str:
    return f'<scoverage statement-count="{statements}" statements-invoked="{invoked}" statement-rate="0"></scoverage>'


class Failing(RecordingRunner):
    def ran(self, command: Command) -> int:
        return 1 if "session clear" not in command.argv else 0


class CoverageReportTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.files.write_text("base/target/scala-3.10.1/scoverage-report/scoverage.xml", xml(10, 7))
        self.files.write_text("http/target/scala-3.10.1/scoverage-report/scoverage.xml", xml(4, 4))
        self.files.write_text("target/scala-3.10.1/scoverage-report/scoverage.xml", xml(14, 11))

    def run_tool(self, runner: RecordingRunner, *argv: str) -> "tuple[int, List[str]]":
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            code = coverage_report.main(["--modules", "base,http", "--sbt", "sbt", "--log", "/log", *argv], self.files,
                                        runner)
        return code, out.getvalue().splitlines()

    def test_one_call_instruments_runs_and_reports_then_the_session_is_cleared(self) -> None:
        runner = RecordingRunner()
        code, _ = self.run_tool(runner)
        self.assertEqual(code, 0)
        first, clear = runner.commands
        self.assertEqual(list(first.argv), ["sbt",
                                            "set base/coverageEnabled := true", 'set base/coverageExcludedFiles := ".*/target/.*"',
                                            "set http/coverageEnabled := true", 'set http/coverageExcludedFiles := ".*/target/.*"',
                                            "all base/Test/test http/Test/test", "base/coverageReport", "http/coverageReport",
                                            "coverageAggregate"])
        self.assertEqual(list(clear.argv), ["sbt", "session clear"])
        self.assertTrue(all(c.env.get("KINOWO_SBT_CACHE_PUBLISH") == "0" for c in runner.commands))

    def test_the_summary_reads_each_module_and_the_aggregate_where_scoverage_wrote_them(self) -> None:
        _, lines = self.run_tool(RecordingRunner())
        self.assertEqual(lines[:4], [coverage_report.HEADER, "base\t10\t7\t3\t70.00", "http\t4\t4\t0\t100.00",
                                     "all\t14\t11\t3\t78.57"])

    def test_a_failed_run_exits_1_and_still_clears_the_session(self) -> None:
        runner = Failing()
        code, lines = self.run_tool(runner)
        self.assertEqual((code, lines), (1, []))
        self.assertEqual(list(runner.commands[-1].argv), ["sbt", "session clear"])


if __name__ == "__main__":
    unittest.main()
