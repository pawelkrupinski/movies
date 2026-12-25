#!/usr/bin/env python3
"""scripts/coverage-report and scripts/mutation-report (code_reports.py) over a recording runner and in-memory files.
Coverage: turned on in the asked modules only, generated sources left out, their specs run, each report and the
aggregate written in ONE sbt call; the summary reads scoverage's default report paths. Mutation: Stryker over every
source of the module under all its specs; a source the log says cannot be emitted once mutated, or whose mutated compile
errors Stryker cannot remove, is left out and the run tried again, a bounded number of times; the newest report.json is counted by status. The workflow's plan: both
reports over every module unless narrowed, and a report's gate only over every module. Both reports: `session clear` after every
run (a failed one too), the shared build cache's publishing off, a failed run exits 1.
Run: python3 scripts/code_reports_test.py"""
from __future__ import annotations

import contextlib
import io
import json
import os
import sys
import unittest
from typing import List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import code_reports  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402

TOO_LARGE = ("[error] Error while emitting /w/target/stryker4s-123/base/src/main/scala/tools/TextLanguage.scala\n"
             "[error] Method too large: tools/TextLanguage$.<clinit> ()V\n")
# Stryker4s 1.1.2 giving up on a source whose compile errors fall outside any mutant (a macro's splice, an implicit
# conversion the mutant switch hides), as sbt colours it (Code reports #5, common).
UNFIXABLE = ("\x1b[0m[\x1b[0m\x1b[31merror\x1b[0m] \x1b[0m\x1b[0mstryker4s.exception.UnableToFixCompilerErrorsException: "
             "Unable to remove non-compiling mutants in the mutated files.\x1b[0m\n"
             "\x1b[0m[\x1b[0m\x1b[31merror\x1b[0m] \x1b[0m\x1b[0mcommon/src/main/scala/tools/ConstructByType.scala: "
             "'Malformed macro.\x1b[0m\n"
             "\x1b[0m[\x1b[0m\x1b[31merror\x1b[0m] \x1b[0m\x1b[0mcommon/src/main/scala/tools/KeyedStore.scala: "
             "'Found:    (String, Int)\x1b[0m\n")


def xml(statements: int, invoked: int) -> str:
    return f'<scoverage statement-count="{statements}" statements-invoked="{invoked}" statement-rate="0"></scoverage>'


def report(*statuses: str) -> str:
    return json.dumps({"files": {"a.scala": {"mutants": [{"status": s} for s in statuses]}}})


class Scripted(RecordingRunner):
    """sbt runs failing with `logs` in turn (each written to /log), then passing; `session clear` always passes."""

    def __init__(self, files: Files, logs: Sequence[str]) -> None:
        super().__init__()
        self.files, self.logs = files, list(logs)

    def ran(self, command: Command) -> int:
        if code_reports.CLEAR in command.argv or not self.logs:
            return 0
        self.files.write_text("/log", self.logs.pop(0))
        return 1

    def report_runs(self) -> List[List[str]]:
        return [list(c.argv) for c in self.commands if code_reports.CLEAR not in c.argv]


class CodeReportsCase(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def run_tool(self, runner: RecordingRunner, *argv: str) -> Tuple[int, List[str]]:
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            code = code_reports.main([*argv, "--sbt", "sbt", "--log", "/log"], self.files, runner, {})
        return code, out.getvalue().splitlines()

    def assert_cleared_unpublished(self, runner: RecordingRunner) -> None:
        self.assertEqual(list(runner.commands[-1].argv), ["sbt", "session clear"])
        self.assertTrue(all(c.env.get("KINOWO_SBT_CACHE_PUBLISH") == "0" for c in runner.commands))


class CoverageReportTest(CodeReportsCase):
    def setUp(self) -> None:
        super().setUp()
        self.files.write_text("base/target/scala-3.10.1/scoverage-report/scoverage.xml", xml(10, 7))
        self.files.write_text("http/target/scala-3.10.1/scoverage-report/scoverage.xml", xml(4, 4))
        self.files.write_text("target/scala-3.10.1/scoverage-report/scoverage.xml", xml(14, 11))

    def test_one_call_instruments_runs_and_reports_then_the_session_is_cleared(self) -> None:
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner, "coverage", "--modules", "base,http")[0], 0)
        self.assertEqual(runner.report_runs(), [[
            "sbt", "set base/coverageEnabled := true", 'set base/coverageExcludedFiles := ".*/target/.*"',
            "set http/coverageEnabled := true", 'set http/coverageExcludedFiles := ".*/target/.*"',
            "all base/Test/test http/Test/test", "base/coverageReport", "http/coverageReport", "coverageAggregate"]])
        self.assert_cleared_unpublished(runner)

    def test_the_summary_reads_each_module_and_the_aggregate_where_scoverage_wrote_them(self) -> None:
        _, lines = self.run_tool(Scripted(self.files, []), "coverage", "--modules", "base,http")
        self.assertEqual(lines[:4], [code_reports.HEADER, "base\t10\t7\t3\t70.00", "http\t4\t4\t0\t100.00",
                                     "all\t14\t11\t3\t78.57"])

    def test_a_failed_run_exits_1_and_still_clears_the_session(self) -> None:
        runner = Scripted(self.files, ["[error] a spec failed\n"])
        self.assertEqual(self.run_tool(runner, "coverage"), (1, []))
        self.assert_cleared_unpublished(runner)


class MutationReportTest(CodeReportsCase):
    def test_the_whole_module_is_mutated_under_all_its_specs_then_the_session_is_cleared(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner, "mutation", "base")[0], 0)
        argv = runner.report_runs()[0]
        self.assertIn('set base/strykerMutate := Seq("base/src/main/scala/**/*.scala")', argv)
        self.assertIn("set base/strykerTestFilter := Seq()", argv)
        self.assertIn("set base/strykerBaseDir := (LocalRootProject / baseDirectory).value", argv)
        self.assertEqual(argv[-1], "base/stryker")
        self.assert_cleared_unpublished(runner)

    def test_the_newest_report_is_counted_by_status(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        self.files.write_text("target/stryker4s-report/2026-12-08/report.json", report("Killed", "Survived", "Killed"))
        code, lines = self.run_tool(Scripted(self.files, []), "mutation", "base")
        self.assertEqual(code, 0)
        self.assertEqual(lines[0], "report: /work/target/stryker4s-report/2026-12-08/report.json")
        self.assertEqual(lines[2:5], ["Killed\t2", "Survived\t1", "total\t3"])

    def test_a_source_that_cannot_be_emitted_is_left_out_and_the_run_tried_again(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [TOO_LARGE])
        code, lines = self.run_tool(runner, "mutation", "base")
        self.assertEqual(code, 0)
        self.assertIn('set base/strykerMutate := Seq("base/src/main/scala/**/*.scala", '
                      '"!base/src/main/scala/tools/TextLanguage.scala")', runner.report_runs()[1])
        self.assertIn("left out: base/src/main/scala/tools/TextLanguage.scala", lines)

    def test_a_source_whose_compile_errors_stryker_cannot_remove_is_left_out_and_the_run_tried_again(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [UNFIXABLE])
        code, lines = self.run_tool(runner, "mutation", "common")
        self.assertEqual(code, 0)
        self.assertIn('set common/strykerMutate := Seq("common/src/main/scala/**/*.scala", '
                      '"!common/src/main/scala/tools/ConstructByType.scala", '
                      '"!common/src/main/scala/tools/KeyedStore.scala")', runner.report_runs()[1])
        self.assertIn("left out: common/src/main/scala/tools/ConstructByType.scala "
                      "common/src/main/scala/tools/KeyedStore.scala", lines)

    def test_a_module_leaving_out_one_more_source_each_round_gets_past_eight_rounds(self) -> None:
        # Code reports #6 (51783892010): worker's mutated Mongo stores failed one a round, and the ninth,
        # VenuePageStore, came after the eight tries were spent.
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        stores = [f"worker/src/main/scala/services/Store{n}.scala" for n in range(12)]
        runner = Scripted(self.files, [f"[error] {path}: 'Found:    (String, String)\n" for path in stores])
        code, lines = self.run_tool(runner, "mutation", "worker")
        self.assertEqual(code, 0)
        self.assertEqual(len(runner.report_runs()), 13)
        self.assertIn(f"left out: {' '.join(stores)}", lines)

    def test_a_path_is_read_whole_even_after_a_debug_line_naming_it_absolute(self) -> None:
        # A debug-level run (strykerDebugLogTestRunnerStdout) also logs `Removing N mutants ... from /abs/<path>: '`;
        # the absolute path is no source to leave out, and no tail of it (`mon/src/...`) is either.
        log = ("\x1b[0m[\x1b[0m\x1b[0mdebug\x1b[0m] \x1b[0m\x1b[0mRemoving 1 mutants with compile errors from "
               "/home/runner/work/movies/movies/common/src/main/scala/tools/KeyedStore.scala: 'L186: no drop\x1b[0m\n"
               "\x1b[0m[\x1b[0m\x1b[31merror\x1b[0m] \x1b[0m\x1b[0mcommon/src/main/scala/tools/ConstructByType.scala: "
               "'Malformed macro.\x1b[0m\n")
        self.assertEqual(code_reports.unemittable(log), ["common/src/main/scala/tools/ConstructByType.scala"])

    def test_a_failed_initial_test_run_is_run_once_more_logging_the_runners_output_and_still_fails(self) -> None:
        # Code reports #6: common, identity and web stopped at "Initial test run failed", which names no test;
        # Stryker's runners print their tests' output only at debug level.
        runner = Scripted(self.files, ["[error] stryker4s.exception.InitialTestRunFailedException: Initial test run "
                                       "failed. Please make sure your tests pass before running Stryker4s.\n"])
        code, _ = self.run_tool(runner, "mutation", "common")
        self.assertEqual(code, 1)
        diagnosis = runner.report_runs()[1]
        self.assertEqual(len(runner.report_runs()), 2)
        self.assertIn("set common/strykerDebugLogTestRunnerStdout := true", diagnosis)
        self.assertIn("set common/stryker/logLevel := Level.Debug", diagnosis)
        self.assertEqual(diagnosis[-1], "common/stryker")

    def test_a_failed_run_still_names_the_sources_it_left_out(self) -> None:
        runner = Scripted(self.files, [TOO_LARGE, "[error] Initial test run failed.\n"])
        err = io.StringIO()
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(err):
            code = code_reports.main(["mutation", "base", "--sbt", "sbt", "--log", "/log"], self.files, runner, {})
        self.assertEqual(code, 1)
        self.assertIn("left out: base/src/main/scala/tools/TextLanguage.scala", err.getvalue())

    def test_a_failure_naming_no_new_source_fails_at_once_and_retries_are_bounded(self) -> None:
        runner = Scripted(self.files, ["[error] some other failure\n"])
        self.assertEqual(self.run_tool(runner, "mutation", "base")[0], 1)
        self.assertEqual(len(runner.report_runs()), 1)
        self.assertIsNone(code_reports.excluded_next(1, TOO_LARGE, [], 0))
        self.assertIsNone(code_reports.excluded_next(0, TOO_LARGE, [], 5))

    def test_no_report_exits_1(self) -> None:
        self.assertEqual(self.run_tool(Scripted(self.files, []), "mutation", "base")[0], 1)


class CoresTest(CodeReportsCase):
    """Ratchets results #2 (2026-12-25): uncapped, the coverage job's sbt and its three test forks burnt 12-13 cores
    of the measure cpuset's 14 where the runner scheduler charges a measurement 4, and every measurement queued."""

    def test_cores_hold_every_jvm_and_run_one_test_fork_at_a_time(self) -> None:
        for argv in (["coverage", "--modules", "base"], ["mutation", "base"]):
            self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
            runner = Scripted(self.files, [])
            out = io.StringIO()
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
                code_reports.main([*argv, "--sbt", "sbt", "--log", "/log", "--cores", "4"], self.files, runner,
                                  {"JAVA_TOOL_OPTIONS": "-Dx=1"})
            for command in runner.commands:
                self.assertEqual(command.env.get("JAVA_TOOL_OPTIONS"), "-Dx=1 -XX:ActiveProcessorCount=4", argv)
                self.assertEqual(command.env.get("KINOWO_TEST_FORKS"), "1", argv)

    def test_no_cores_leaves_the_environment_as_it_was(self) -> None:
        runner = Scripted(self.files, [])
        self.run_tool(runner, "coverage", "--modules", "base")
        self.assertTrue(all("JAVA_TOOL_OPTIONS" not in c.env and "KINOWO_TEST_FORKS" not in c.env
                            for c in runner.commands))

    def test_the_workflow_caps_both_reports_at_the_schedulers_measurement_budget(self) -> None:
        sys.path.insert(0, os.path.join(code_reports.TOOLS, "scripts", "ci"))
        from runner_scheduling.model import Config  # noqa: E402
        budget = int(Config().job_cpus["measure"])
        with open(os.path.join(code_reports.TOOLS, ".github", "workflows", "code-reports.yml"), encoding="utf-8") as f:
            workflow = f.read()
        for tool in ("scripts/coverage-report", "scripts/mutation-report"):
            runs = [line for line in workflow.splitlines() if line.strip().startswith(tool)]
            self.assertTrue(runs and all(f"--cores {budget}" in line for line in runs), tool)


class PlanTest(unittest.TestCase):
    def test_a_scheduled_run_writes_both_reports_over_every_module(self) -> None:
        every = list(code_reports.PRODUCTION_MODULES)
        self.assertEqual(code_reports.plan("", []), ["coverage=true", "mutation=true", f"coverage-modules={','.join(every)}",
                                                     f"mutation-modules={json.dumps(every)}", "coverage-gate=true",
                                                     "mutation-gate=true"])

    def test_a_dispatch_narrows_the_reports_and_the_modules_in_the_build_order(self) -> None:
        self.assertEqual(code_reports.plan("mutation", ["web", "base"]),
                         ["coverage=false", "mutation=true", "coverage-modules=base,web", 'mutation-modules=["base", "web"]',
                          "coverage-gate=false", "mutation-gate=false"])

    def test_a_gate_runs_only_over_its_report_of_every_module(self) -> None:
        every = list(code_reports.PRODUCTION_MODULES)
        self.assertEqual(code_reports.plan("coverage", every)[-2:], ["coverage-gate=true", "mutation-gate=false"])
        self.assertEqual(code_reports.plan("both", every[1:])[-2:], ["coverage-gate=false", "mutation-gate=false"])

    def test_an_unknown_report_or_module_exits_2(self) -> None:
        for argv in (["plan", "--reports", "speed"], ["plan", "--modules", "testkit"]):
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(code_reports.main(argv, Files.in_memory(), RecordingRunner(), {}), 2, argv)


if __name__ == "__main__":
    unittest.main()
