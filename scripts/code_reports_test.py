#!/usr/bin/env python3
"""scripts/coverage-report and scripts/mutation-report (code_reports.py) over a recording runner and in-memory files.
Coverage: turned on in the asked modules only, generated sources left out, their specs run, each report and the
aggregate written in ONE sbt call; the summary reads scoverage's default report paths. Mutation: Stryker over every
source of the module under all its specs, run once (the stryker4s fork the workflow lays in mutates every source, so none
is left out and nothing retried); the newest report.json is counted by status. The workflow: the fork laid in, and its
token passed, in the mutation job alone; its plan: both reports over every module unless narrowed, and a report's gate
only over every module. Both reports: `session clear` after every
run (a failed one too), the shared build cache's publishing off, a failed run exits 1.
Run: python3 scripts/code_reports_test.py"""
from __future__ import annotations

import contextlib
import fnmatch
import io
import json
import os
import re
import sys
import unittest
from typing import List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import code_reports  # noqa: E402
import mutation_check  # noqa: E402
import mutation_tuning  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402
from vcs.tool_github import InMemoryGh  # noqa: E402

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

    def coverage_argv(self, *argv: str) -> List[str]:
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner, "coverage", *argv)[0], 0)
        return runner.report_runs()[0]

    def test_the_integration_suites_of_web_and_worker_run_after_the_unit_specs_before_the_reports(self) -> None:
        argv = self.coverage_argv("--modules", "base,web,worker")
        self.assertEqual(argv[argv.index("all base/Test/test web/Test/test worker/Test/test") + 1],
                         "all web/IntegrationTest/test worker/IntegrationTest/test")
        self.assertLess(argv.index("all web/IntegrationTest/test worker/IntegrationTest/test"),
                        argv.index("base/coverageReport"))

    def test_a_module_without_an_it_config_gets_no_integration_run(self) -> None:
        self.assertFalse([a for a in self.coverage_argv("--modules", "base,http") if "IntegrationTest" in a])
        self.assertEqual(self.coverage_argv("--modules", "base,worker")[-4], "all worker/IntegrationTest/test")

    def test_common_integration_suites_join_the_coverage_run(self) -> None:
        self.assertIn("all common/IntegrationTest/test", self.coverage_argv("--modules", "common"))

    def test_identity_integration_suites_join_the_coverage_run(self) -> None:
        self.assertIn("all identity/IntegrationTest/test", self.coverage_argv("--modules", "identity"))

    def test_no_integration_flag_runs_unit_specs_only(self) -> None:
        self.assertFalse([a for a in self.coverage_argv("--modules", "web,worker", "--no-integration")
                          if "IntegrationTest" in a])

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

    def test_a_module_with_integration_suites_runs_them_in_its_shard_with_a_database_a_jvm(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.run_tool(runner, "mutation", "worker")
        argv = runner.report_runs()[0]
        widened = [a for a in argv if a.startswith("set worker / Test / ")]
        self.assertEqual([a.split(" ")[5] for a in widened], ["fullClasspath", "testGrouping", "envVars", "testOptions"])
        self.assertIn("IntegrationTest / classDirectory", widened[0])
        self.assertIn("(worker / integrationOnlyClasspath).value", widened[0])
        self.assertIn("IntegrationTest / testGrouping", widened[1])
        self.assertIn('"TEST_DATABASE_PER_JVM" -> "true"', widened[2])
        self.assertIn('"-l", "integration.LiveSites"', widened[3])
        self.assertEqual(argv[-1], "worker/stryker")
        self.assertEqual(argv[-5:-1], widened)

    def test_the_it_classpath_takes_nothing_the_widened_test_run_would_miss(self) -> None:
        """Mutation of changed files #5: identity's test classes were on worker's `it` classpath alone, so the widened run's
        ResolverAllocationIntegrationSpec could not load ResolverAllocationSpec and every worker mutation run failed."""
        with open(os.path.join(code_reports.TOOLS, "build.sbt"), encoding="utf-8") as build:
            added = re.findall(r"^ *IntegrationTest / unmanagedClasspath \++=(.*?),?$", build.read(), re.M)
        on_test_too = {"(Test / fullClasspath).value", "(Fixtures / exportedProducts).value"}
        self.assertTrue(added)
        self.assertEqual({"integrationOnlyClasspath.value"}, {a.strip() for a in added} - on_test_too)

    def test_a_kept_compile_writes_the_mutated_classes_apart_from_a_static_copy_removed_first_fresh_changes_nothing(self) -> None:
        # Run 52438186394: the mutated compile recompiled identity's 295 main and 316 test sources (108 s): its source paths
        # (a fresh temporary copy) and options differ from the build's own. Kept, both are the same as the last mutated
        # compile's, whose classes and analysis sit in a crossTarget of their own.
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        self.files.write_text("target/stryker4s-tmpDir/base/src/main/scala/A.scala", "old copy")
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner, "mutation", "base", "--compile", "kept")[0], 0)
        argv = runner.report_runs()[0]
        self.assertIn("set base/strykerStaticTmpDir := true", argv)
        self.assertIn('set base/crossTarget := (base/target).value / "stryker4s-compile"', argv)
        self.assertEqual(argv[-1], "base/stryker")
        self.assertFalse(self.files.exists("target/stryker4s-tmpDir"))  # the fork refuses an existing static copy
        fresh = Scripted(self.files, [])
        self.run_tool(fresh, "mutation", "base")
        self.assertEqual([a for a in fresh.report_runs()[0] if "crossTarget" in a or "StaticTmpDir" in a], [])

    def test_per_test_coverage_and_longest_first_reach_the_run_only_when_asked(self) -> None:
        # The fork's 1.1.2-bitcashier.11 settings, opt-in until a run with each agrees with one without, mutant for mutant
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.run_tool(runner, "mutation", "base", "--coverage-analysis", "perTest", "--mutant-order", "longest-first")
        argv = runner.report_runs()[0]
        self.assertIn('set base/strykerCoverageAnalysis := "perTest"', argv)
        self.assertIn('set base/strykerMutantOrder := "longest-first"', argv)
        plain = Scripted(self.files, [])
        self.run_tool(plain, "mutation", "base")
        self.assertEqual([a for a in plain.report_runs()[0] if "CoverageAnalysis" in a or "MutantOrder" in a], [])

    def test_a_per_mutant_timeout_reaches_the_run_with_its_measured_factor_only_when_asked(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.run_tool(runner, "mutation", "base", "--timeout-scope", "per-mutant")
        argv = runner.report_runs()[0]
        self.assertIn('set base/strykerTimeoutScope := "per-mutant"', argv)
        self.assertIn("set base/strykerTimeoutFactor := 3.0", argv)
        plain = Scripted(self.files, [])
        self.run_tool(plain, "mutation", "base")
        self.assertEqual([a for a in plain.report_runs()[0] if "strykerTimeout" in a], [])

    def test_named_specs_narrow_the_run_and_the_excluded_harnesses_stay_out(self) -> None:
        tuning = mutation_tuning.Tuning(tests=("services.identity.ASpec", "services.identity.BSpec"))
        line = next(c for c in code_reports.mutation_commands("identity", "2", tuning=tuning) if "strykerTestFilter" in c)
        self.assertTrue(line.startswith('set identity/strykerTestFilter := Seq("!services.identity.agreement.'))
        self.assertTrue(line.endswith(', "services.identity.ASpec", "services.identity.BSpec")'))

    def test_a_module_without_them_is_mutated_under_its_unit_specs_alone(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        self.run_tool(runner, "mutation", "base")
        self.assertEqual([a for a in runner.report_runs()[0] if "/ Test / " in a], [])

    def test_the_sbt_flag_is_a_command_line_so_a_wrapper_can_stamp_the_log(self) -> None:
        self.assertEqual(code_reports.sbt_program("scripts/ci/stamp-lines.sh sbt"), ["scripts/ci/stamp-lines.sh", "sbt"])
        self.assertEqual(code_reports.sbt_program("sbt"), ["sbt"])

    def test_identity_s_whole_resolve_harnesses_are_left_out_of_its_mutation_run_alone(self) -> None:
        # Code reports run 52017996763: identity's shards passed the 6 h limit, each mutant paying every covering test, and
        # the three harnesses replaying whole resolves cover every resolver mutant (a probe of AcceptanceRule.scala: 59 of
        # each mutant's covering tests, none of its kills).
        line = next(c for c in code_reports.mutation_commands("identity", "2") if "strykerTestFilter" in c)
        self.assertEqual(line, 'set identity/strykerTestFilter := Seq("!services.identity.agreement.IncrementalWholeEquivalenceSpec", '
                               '"!services.identity.agreement.LateInputEquivalenceSpec", "!services.identity.agreement.RoundAllocationBudgetsSpec")')
        self.assertIn("set common/strykerTestFilter := Seq()", code_reports.mutation_commands("common", "2"))
        self.assertNotIn("Spec", " ".join(c for c in code_reports.coverage_commands(["identity"])))
        for module, specs in code_reports.MUTATION_EXCLUDED_SPECS.items():
            for spec in specs:  # a renamed or deleted harness would leave the filter excluding nothing
                self.assertTrue(os.path.isfile(os.path.join(code_reports.TOOLS, module, "src", "test", "scala",
                                                            *spec.split(".")[:-1], spec.split(".")[-1] + ".scala")), spec)

    def test_a_mutation_run_leaves_out_the_cases_that_measure_the_jvm(self) -> None:
        # Code reports 52976613528: stryker's initial test run failed on ListingKeySpec's allocation bound (694144 bytes against
        # 630275; its instrumentation allocates in the code under test) and aborted common-2of3. Every module's run excludes the tag.
        for module in ("common", "identity", "worker"):
            self.assertIn(f'set {module}/Test/testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-l", '
                          f'"tools.costs.MeasuresPerformance")', code_reports.mutation_commands(module, "2"))

    def test_the_newest_report_is_counted_by_status(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        self.files.write_text("target/stryker4s-report/2026-12-08/report.json", report("Killed", "Survived", "Killed"))
        code, lines = self.run_tool(Scripted(self.files, []), "mutation", "base")
        self.assertEqual(code, 0)
        self.assertEqual(lines[0], "report: /work/target/stryker4s-report/2026-12-08/report.json")
        self.assertEqual(lines[1:4], ["Killed\t2", "Survived\t1", "total\t3"])

    def test_a_shard_mutates_its_sources_alone_and_the_shards_cover_every_source_once(self) -> None:
        sources = {f"identity/src/main/scala/s/F{i}.scala": "x" * (i * 10) for i in range(1, 14)}
        for path, text in sources.items():
            self.files.write_text(path, text)
        self.files.write_text("identity/src/main/scala/s/notes.md", "not scala")
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        mutated: List[List[str]] = []
        for shard in range(1, 4):
            runner = Scripted(self.files, [])
            self.assertEqual(self.run_tool(runner, "mutation", "identity", "--shard", f"{shard}/3")[0], 0)
            line = next(a for a in runner.report_runs()[0] if a.startswith("set identity/strykerMutate"))
            mutated.append(re.findall(r'"([^"]+)"', line))
        self.assertEqual(sorted(p for group in mutated for p in group), sorted(sources))
        self.assertTrue(all(len(group) >= 4 for group in mutated))

    def test_a_pinned_source_stays_in_its_shard_a_new_one_joins_the_lightest_and_a_deleted_one_drops_out(self) -> None:
        for name, size in (("A", 50), ("B", 10), ("C", 10), ("New", 5)):
            self.files.write_text(f"identity/src/main/scala/s/{name}.scala", "x" * size)
        pins = {"identity/src/main/scala/s/A.scala": 1, "identity/src/main/scala/s/B.scala": 2,
                "identity/src/main/scala/s/C.scala": 2, "identity/src/main/scala/s/Gone.scala": 1}
        self.files.write_text(code_reports.SHARD_FILE, "# header\n" + "".join(f"identity\t{i}\t{p}\n" for p, i in pins.items()) +
                              "other\t1\tother/src/main/scala/X.scala\n")
        self.assertEqual(code_reports.shard_sources(self.files, "identity", "1/2"), ["identity/src/main/scala/s/A.scala"])
        # New (5 bytes) joins shard 2, which holds 20 bytes against shard 1's 50
        self.assertEqual(code_reports.shard_sources(self.files, "identity", "2/2"),
                         [f"identity/src/main/scala/s/{n}.scala" for n in ("B", "C", "New")])

    def test_every_production_source_of_a_sharded_module_is_in_exactly_one_pinned_shard(self) -> None:
        for module, count in code_reports.SHARDED_MODULES.items():
            disk = Files(LocalDisk(), code_reports.TOOLS)
            members = [p for i in range(1, count + 1) for p in code_reports.shard_sources(disk, module, f"{i}/{count}")]
            sources = sorted(os.path.relpath(p, disk.path("")) for p in disk.under(f"{module}/src/main/scala")
                             if p.endswith(".scala"))
            self.assertEqual(sorted(members), sources)
            pinned = code_reports.pinned_shards(tool_file(code_reports.SHARD_FILE), module)
            self.assertTrue(all(1 <= shard <= count for shard in pinned.values()))

    def test_every_module_past_one_rows_ceiling_is_sharded_and_every_source_of_a_sharded_module_pinned(self) -> None:
        # Code reports 52637982434 (2026-12-30): common's one row took 323 of its 360 minutes; web and worker (18 and 45
        # thousand lines, worker more than common's 36) never finished a row in any run; a killed row writes no report.
        self.assertEqual({m: c for m, c in code_reports.SHARDED_MODULES.items()},
                         {"common": 3, "identity": 12, "scrapers": 2, "web": 2, "worker": 4})
        disk = Files(LocalDisk(), code_reports.TOOLS)
        for module in code_reports.SHARDED_MODULES:
            pinned = code_reports.pinned_shards(tool_file(code_reports.SHARD_FILE), module)
            sources = {os.path.relpath(p, disk.path("")) for p in disk.under(f"{module}/src/main/scala") if p.endswith(".scala")}
            self.assertEqual(sources - set(pinned), set(), module)

    def test_a_malformed_shard_is_a_usage_error(self) -> None:
        for shard in ("0/3", "4/3", "x", "1/"):
            with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as raised:
                self.run_tool(Scripted(self.files, []), "mutation", "identity", "--shard", shard)
            self.assertEqual(raised.exception.code, 2, shard)

    def test_a_failed_run_is_not_tried_again_and_exits_1(self) -> None:
        # The stopgap gone: upstream 1.1.2's unemittable or unfixable sources were left out and the run tried again
        # (Code reports #5, #6); the fork mutates them, so a failure is the run's verdict.
        runner = Scripted(self.files, ["[error] Error while emitting /w/target/stryker4s-1/base/src/main/scala/A.scala\n",
                                       "[error] Initial test run failed.\n"])
        self.assertEqual(self.run_tool(runner, "mutation", "base")[0], 1)
        self.assertEqual(len(runner.report_runs()), 1)

    def test_no_report_exits_1(self) -> None:
        self.assertEqual(self.run_tool(Scripted(self.files, []), "mutation", "base")[0], 1)

    def test_the_previous_report_handed_in_orders_the_fork_s_tests_and_none_handed_in_sets_nothing(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-01/report.json", report("Killed"))
        self.files.write_text("target/previous/stryker4s-report/2026-11-01/report.json", report("Killed"))
        self.files.write_text("target/previous/stryker4s-report/2026-11-08/report.json", report("Survived"))
        runner = Scripted(self.files, [])
        self.assertEqual(self.run_tool(runner, "mutation", "base", "--previous-report", "target/previous")[0], 0)
        argv = runner.report_runs()[0]
        self.assertIn('set base/strykerPreviousReport := file("/work/target/previous/stryker4s-report/2026-11-08/report.json")',
                      argv)
        self.assertEqual(argv[-1], "base/stryker")
        for missing in ([], ["--previous-report", "target/none"]):
            runner = Scripted(self.files, [])
            self.assertEqual(self.run_tool(runner, "mutation", "base", *missing)[0], 0)
            self.assertFalse([a for a in runner.report_runs()[0] if "strykerPreviousReport" in a], missing)


class MethodLevelTest(CodeReportsCase):
    """The fork's method level (1.1.2-bitcashier.10, extreme mutation): an opt-in first pass, reported apart and never
    gated: its report leaves the directory the surviving-mutants gate reads, and its summary says it is not the operator run."""

    def test_the_method_level_sets_the_fork_s_level_hands_no_previous_report_and_moves_its_report_off_the_gate(self) -> None:
        self.files.write_text("target/previous/stryker4s-report/2026-11-08/report.json", report("Killed"))
        self.files.write_text("target/stryker4s-report/2026-12-28/report.json", report("Killed", "Survived", "Ignored"))
        runner = Scripted(self.files, [])
        code, lines = self.run_tool(runner, "mutation", "base", "--level", "method", "--previous-report", "target/previous")
        self.assertEqual(code, 0)
        argv = runner.report_runs()[0]
        self.assertIn('set base/strykerMutationLevel := "method"', argv)
        self.assertFalse([a for a in argv if "strykerPreviousReport" in a])
        self.assertEqual(argv[-1], "base/stryker")
        self.assertEqual(lines[0], code_reports.METHOD_LEVEL_NOTE)
        self.assertIn("NOT the operator run", lines[0])
        self.assertEqual(lines[1], "report: /work/target/method-level-report/2026-12-28/report.json")
        self.assertEqual(lines[2:6], ["Ignored\t1", "Killed\t1", "Survived\t1", "total\t3"])
        self.assertFalse(self.files.exists("target/stryker4s-report/2026-12-28/report.json"))
        # the gate's glob (ratchets.tsv `mutants-reports`) holds nothing of the method level's
        self.assertIn("setting\tmutants-reports\ttarget/stryker4s-report/*/report.json", tool_file("ratchets.tsv"))
        self.assertFalse(code_reports.METHOD_REPORTS.startswith(code_reports.REPORTS))

    def test_the_method_level_writes_a_worklist_of_its_surviving_methods_beside_its_report(self) -> None:
        method = {"files": {
            "base/src/main/scala/B.scala": {"mutants": [
                {"status": "Survived", "mutatorName": "MethodBody", "replacement": "Nil", "description": "def b: List[Int]",
                 "location": {"start": {"line": 30}}},
                {"status": "Killed", "location": {"start": {"line": 5}}},
                {"status": "NoCoverage", "mutatorName": "MethodBody", "replacement": "0", "location": {"start": {"line": 9}}}]},
            "base/src/main/scala/A.scala": {"mutants": [
                {"status": "Survived", "mutatorName": "MethodBody", "replacement": "\"\"", "location": {"start": {"line": 2}}}]}}}
        self.files.write_text("target/stryker4s-report/2026-12-28/report.json", json.dumps(method))
        code, lines = self.run_tool(Scripted(self.files, []), "mutation", "base", "--level", "method")
        self.assertEqual(code, 0)
        self.assertEqual(self.files.read_text(code_reports.METHOD_WORKLIST).splitlines(), [
            'base/src/main/scala/A.scala\t2\tSurvived\tMethodBody -> ""',
            "base/src/main/scala/B.scala\t9\tNoCoverage\tMethodBody -> 0",
            "base/src/main/scala/B.scala\t30\tSurvived\tdef b: List[Int]"])
        self.assertIn("worklist: /work/target/method-level-report/worklist.tsv (3 methods)", lines)
        self.assertFalse(code_reports.METHOD_WORKLIST.startswith(code_reports.REPORTS))

    def test_the_scheduled_run_does_the_method_pass_first_then_the_operator_pass_and_keeps_the_method_report_apart(self) -> None:
        mutation = workflow_text().split("\n    mutation:\n", 1)[1].split("\n    mutants-gate:\n", 1)[0]
        first, second = mutation.index("name: Method-level first pass of"), mutation.index("name: Mutation testing of")
        self.assertLess(first, second)
        method_step = mutation[first:second]
        self.assertIn("if: needs.plan.outputs.mutation-level == 'operator'", method_step)
        self.assertIn("continue-on-error: true", method_step)
        self.assertIn("--level method", method_step)
        self.assertNotIn("--previous-report", method_step)
        self.assertIn("target/method-level-report/worklist.tsv", method_step)
        # its artifact is its own, so the operator artifact (the gate's, the next run's previous report) holds none of it
        self.assertIn("name: method-level-report-${{ matrix.name }}", mutation)
        self.assertIn("name: mutation-report-${{ matrix.name }}\n                  overwrite", mutation)
        operator_upload = mutation.split("name: mutation-report-${{ matrix.name }}\n                  overwrite", 1)[1].split("- uses:", 1)[0]
        self.assertNotIn("method-level-report", operator_upload)

    def test_the_operator_level_is_the_default_and_sets_no_level(self) -> None:
        self.files.write_text("target/stryker4s-report/2026-12-28/report.json", report("Killed"))
        runner = Scripted(self.files, [])
        code, lines = self.run_tool(runner, "mutation", "base")
        self.assertEqual(code, 0)
        self.assertFalse([a for a in runner.report_runs()[0] if "strykerMutationLevel" in a])
        self.assertTrue(lines[0].startswith("report: /work/target/stryker4s-report/"))

    def test_the_method_level_plan_is_a_mutation_report_alone_with_no_gate_and_no_previous_report(self) -> None:
        every = list(code_reports.PRODUCTION_MODULES)
        lines = code_reports.plan("", every, {"base": "8"}, "method")
        self.assertIn("coverage=false", lines)
        self.assertIn("mutation=true", lines)
        self.assertIn("mutation-level=method", lines)
        self.assertEqual(lines[-2:], ["coverage-gate=false", "mutation-gate=false"])
        rows = json.loads(next(l for l in lines if l.startswith("mutation-rows="))[len("mutation-rows="):])
        self.assertEqual({r["previous"] for r in rows}, {""})
        for reports, level in (("both", "method"), ("coverage", "method"), ("mutation", "extreme")):
            with self.assertRaises(ValueError):
                code_reports.plan(reports, [], None, level)

    def test_the_workflow_names_the_method_level_s_artifact_apart_from_the_gate_s_pattern(self) -> None:
        workflow = workflow_text()
        mutation = workflow.split("\n    mutation:\n", 1)[1].split("\n    mutants-gate:\n", 1)[0]
        self.assertIn('--level "$LEVEL"', mutation)
        self.assertIn("pattern: mutation-report-*", workflow)
        self.assertFalse(fnmatch.fnmatch("method-level-report-identity-2of12", "mutation-report-*"))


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
        workflow = workflow_text()
        for tool in ("scripts/coverage-report", "scripts/mutation-report"):
            runs = [line for line in workflow.splitlines() if line.strip().startswith(tool)]
            self.assertTrue(runs and all(f"--cores {budget}" in line for line in runs), tool)

    def test_the_weekly_rows_keep_the_mutated_compile_and_leave_the_unqualified_speedups_off(self) -> None:
        # docs/design/mutation-speedup.md, "Defaults, 2026-12-31": the kept compile agreed with the fresh one mutant for
        # mutant (identity-2of12, base); per-mutant timeouts turned Survived mutants into Timeouts on 4 of 7 rows, and
        # 4 test-runners 33 more, so those stay off until a row's own numbers move them.
        runs = [line for line in workflow_text().splitlines() if line.strip().startswith("scripts/mutation-report")]
        self.assertEqual(2, len(runs))
        for line in runs:
            self.assertIn('--compile "${COMPILE:-kept}"', line)
            self.assertIn('--concurrency "${CONCURRENCY:-2}"', line)
            self.assertIn('--coverage-analysis "${ANALYSIS:-perTestFile}"', line)
            self.assertIn('--mutant-order "${ORDER:-source}"', line)
            self.assertIn('--timeout-scope "${TIMEOUT:-global}"', line)


    def test_both_reports_queue_in_the_measure_lane_one_mutation_row_at_a_time(self) -> None:
        # The owner, 2026-12-28 ("Run on movies-measure"): on the explorer lane, admitted last, the rows almost never got a
        # runner. One runner at most still (Library parity #70: Code reports #18's three rows at once held movies-measure 5 h).
        workflow = workflow_text()
        self.assertIn("run: scripts/ci/measure-lane.sh measure >> \"$GITHUB_OUTPUT\"", workflow)
        self.assertNotIn("measure-lane.sh explore", workflow)
        for job in ("coverage", "mutation"):
            block = job_block(workflow, job)
            runs_on = [line for line in block.splitlines() if line.strip().startswith("runs-on:")]
            self.assertEqual(1, len(runs_on), job)
            self.assertIn("fromJSON(needs.plan.outputs.measure-runner)", runs_on[0], job)
        # ... and each asks for its run's pin too, so ci-runner's scheduler serves the oldest run's jobs first (2026-12-30)
        self.assertIn("steps.lane.outputs.label || 'movies-measure', github.run_id", job_block(workflow, "plan"))
        self.assertIn("max-parallel: 1\n", job_block(workflow, "mutation"))


def job_block(workflow: str, job: str) -> str:
    return workflow.split(f"\n    {job}:\n", 1)[1].split("\n            - uses: actions/checkout", 1)[0]


def workflow_text() -> str:
    with open(os.path.join(code_reports.TOOLS, ".github", "workflows", "code-reports.yml"), encoding="utf-8") as f:
        return f.read()


def tool_file(path: str) -> str:
    with open(os.path.join(code_reports.TOOLS, path), encoding="utf-8") as f:
        return f.read()


class RatchetsResultsTest(unittest.TestCase):
    """The debt stats read uncovered code and surviving mutants from ratchets-results-<measure>-<sha> artifacts of this
    workflow's main runs; with none uploaded they read as never measured."""

    def test_each_gate_records_its_rows_and_uploads_them_as_its_ratchets_results(self) -> None:
        workflow = workflow_text()
        for gate, job, plan_output in (("uncovered", "coverage", "coverage-gate"), ("mutants", "mutants-gate", "mutation-gate")):
            block = workflow.split(f"\n    {job}:\n", 1)[1]
            block = re.split(r"\n    [a-z-]+:\n", block, maxsplit=1)[0]
            judged = block.index(f"python3 -B -m ratchets.{gate}_gate check")
            self.assertIn("RATCHETS_RESULTS_DIR: ${{ runner.temp }}/ratchets-results", block[:judged])
            condition = f"if: ${{{{ !cancelled() && needs.plan.outputs.{plan_output} == 'true' }}}}"
            written = block[block.index(f"name: The {gate} gate's ratchets results"):]
            self.assertGreater(block.index(f"name: The {gate} gate's ratchets results"), judged)
            run, upload = written.split("- uses: actions/upload-artifact@v6", 1)
            upload = upload.split("- uses:", 1)[0]
            self.assertIn(condition, run)
            self.assertIn('-m ratchets.results --out target/ratchets-results.json --root . --from-dir "$RUNNER_TEMP/ratchets-results"', run)
            self.assertIn(condition, upload)
            self.assertIn(f"name: ratchets-results-{gate}-${{{{ github.sha }}}}\n", upload)
            self.assertIn("path: target/ratchets-results.json\n", upload)
            self.assertIn("retention-days: 30\n", upload)


class ConcurrencyTest(unittest.TestCase):
    def test_a_one_row_dispatch_never_replaces_a_waiting_full_run(self) -> None:
        # GitHub keeps one waiting run a group, a newer one replacing it: the weekly full run of 2026-12-26 (52014732994)
        # and every full dispatch since sat waiting behind a measurement and were replaced by the next one-row dispatch,
        # so no full run finished and the surviving-mutants count went unmeasured. A row's dispatch is a lane of its own.
        block = workflow_text().split("\nconcurrency:\n", 1)[1].split("\n\n", 1)[0]
        self.assertIn("group: code-reports-${{ inputs.modules }}", block)
        self.assertIn("cancel-in-progress: false", block)


class MutatedSourcesTest(unittest.TestCase):
    def test_a_failed_mutation_job_uploads_the_mutated_sources(self) -> None:
        text = workflow_text()
        self.assertIn("name: mutated-sources-${{ matrix.name }}", text)
        self.assertIn("path: target/stryker4s-*/**/src/main/scala/", text)

    def test_the_mutated_compile_drops_the_options_stryker_s_printed_mutants_break(self) -> None:
        # Code reports 52275865594 (identity-2of12, 2026-12-28): identity's -source:future (732e9d8366) refused all 331
        # printed mutants' `if (c) a else b` ("not allowed under -new-syntax") and the row died in its first compile.
        for commands in (code_reports.mutation_commands("identity", "2"),
                         code_reports.mutation_commands("base", "2", ["base/src/main/scala/A.scala"])):
            module = commands[-1].split("/", 1)[0]
            self.assertIn(f'set {module}/scalacOptions ~= (_.filterNot(_ == "-Werror"))', commands)
            # Compile-scoped: build.sbt's sourceFuture adds it there, past the unscoped key's reach
            self.assertIn(f'set {module}/Compile/scalacOptions ~= (_.filterNot(_ == "-source:future"))', commands)
            # Mutation of changed files #40: IdentityCalibration.model's mutated null check left `m` a `ScopeModel | Null` on
            # its last line, which no mutant owns: the fork could not roll it back and wrote no report
            self.assertIn(f'set {module}/Compile/scalacOptions ~= (_.filterNot(_ == "-Yexplicit-nulls"))', commands)

    def test_the_mutation_run_keeps_its_mutated_copy_and_starts_without_old_ones(self) -> None:
        commands = code_reports.mutation_commands("identity", "2")
        self.assertIn("set identity/strykerCleanTmpDir := false", commands)
        self.assertEqual("identity/stryker", commands[-1])
        self.assertIn("rm -rf target/stryker4s-[0-9]*", workflow_text())

    def test_a_kept_compile_leaves_no_static_copy_for_the_attempt_after_a_compile_error(self) -> None:
        # Mutation of changed files #38: 3 mutants of ConstraintSolver did not compile under -Yexplicit-nulls; the fork
        # removed them and ran again, and died on the static copy its own first attempt had been told to leave behind.
        commands = code_reports.mutation_commands("identity", "2", tuning=mutation_tuning.Tuning(mutation_tuning.CompileMode.KEPT))
        self.assertIn("set identity/strykerStaticTmpDir := true", commands)
        self.assertEqual([c for c in commands if "strykerCleanTmpDir" in c], [])  # the fork's default: deleted


class StrykerForkTest(unittest.TestCase):
    """The owner's route (2026-12-26): the mutation runs take sbt-stryker4s from bitcashier's GitHub
    Packages, and nothing else needs its token: the normal build keeps upstream."""

    def test_the_mutation_job_alone_lays_the_fork_in_and_gets_the_token(self) -> None:
        jobs = workflow_text().split("\n    mutation:\n", 1)
        self.assertEqual(len(jobs), 2)
        mutation_job = jobs[1].split("\n    mutants-gate:\n", 1)[0]
        self.assertIn("cp .github/stryker4s-fork/plugins.sbt project/stryker4s.sbt", mutation_job)
        self.assertIn("cp .github/stryker4s-fork/resolvers.sbt stryker4s-fork.sbt", mutation_job)
        token = "STRYKER4S_PACKAGES_TOKEN: ${{ secrets.STRYKER4S_PACKAGES_TOKEN }}"
        self.assertIn(token, mutation_job)
        self.assertEqual(workflow_text().count("secrets.STRYKER4S_PACKAGES_TOKEN"), mutation_job.count(
            "secrets.STRYKER4S_PACKAGES_TOKEN"))

    def test_the_common_mutation_run_widens_to_its_integration_suites(self) -> None:
        commands = code_reports.mutation_commands("common", "2")
        self.assertIn("set common / Test / testGrouping := (common / Test / testGrouping).value ++ (common / IntegrationTest / testGrouping).value",
                      commands)
        self.assertIn('set common / Test / envVars += ("TEST_DATABASE_PER_JVM" -> "true")', commands)

    def test_the_identity_mutation_run_widens_to_its_integration_suites_in_every_shard(self) -> None:
        sources = ["identity/src/main/scala/s/A.scala"]
        for commands in (code_reports.mutation_commands("identity", "2"), code_reports.mutation_commands("identity", "2", sources)):
            self.assertIn("set identity / Test / testGrouping := (identity / Test / testGrouping).value ++ (identity / IntegrationTest / testGrouping).value",
                          commands)
            self.assertIn('set identity / Test / envVars += ("TEST_DATABASE_PER_JVM" -> "true")', commands)
            self.assertEqual("identity/stryker", commands[-1])

    def test_the_integration_modules_alone_start_mongo_and_know_where_it_is(self) -> None:
        job = workflow_text().split("\n    mutation:\n", 1)[1].split("\n    mutants-gate:\n", 1)[0]
        self.assertEqual(job.count("scripts/ci/start-mongo-replset.sh"), 1)
        self.assertEqual(job.count("if: matrix.module == 'common' || matrix.module == 'identity' || matrix.module == 'web' || matrix.module == 'worker'"), 2)
        self.assertIn("MONGODB_URI: mongodb://127.0.0.1:27017/kinowo?directConnection=true", job)
        self.assertIn("ubuntu-22.04", job)

    def test_the_overlay_names_the_fork_and_the_normal_build_keeps_upstream(self) -> None:
        self.assertIn("-bitcashier.", tool_file(".github/stryker4s-fork/plugins.sbt"))  # the version itself: stryker_fork_test.py
        self.assertNotIn("strykerTimeoutScope", tool_file(".github/stryker4s-fork/resolvers.sbt"))  # per-mutant turned Killed into Timeout
        self.assertIn("maven.pkg.github.com/bitcashier/stryker4s", tool_file(".github/stryker4s-fork/resolvers.sbt"))
        self.assertIn('"sbt-stryker4s" % "1.1.2")', tool_file("project/stryker4s.sbt"))
        self.assertNotIn("sbt-stryker4s\" %", tool_file("project/refactor-tools.sbt"))

    def test_log_calls_below_error_are_ignored_by_name_so_no_production_method_of_ours_has_one(self) -> None:
        self.assertEqual(mutation_check.IGNORED_LOG_CALLS, ("trace", "debug", "info", "warn"))  # ERROR texts stay mutated and asserted
        clashes = production_defs_named(mutation_check.IGNORED_LOG_CALLS)
        self.assertEqual(clashes, [])

    def test_every_run_local_or_ci_sets_the_ignored_log_calls_from_the_one_source_and_the_overlay_holds_no_copy(self) -> None:
        wanted = 'set ThisBuild / strykerMacroCalls := Seq("trace", "debug", "info", "warn")'
        for level in ("operator", "method"):
            self.assertEqual(code_reports.mutation_commands("http", "2", level=level).count(wanted), 1)
        self.assertNotIn("strykerMacroCalls", tool_file(".github/stryker4s-fork/resolvers.sbt"))
        for path in (".github/workflows/code-reports.yml", ".github/workflows/mutation-changed.yml"):
            self.assertNotIn("strykerMacroCalls", tool_file(path))

    def test_each_row_hands_the_fork_its_previous_run_s_report(self) -> None:
        workflow = workflow_text()
        mutation_job = workflow.split("\n    mutation:\n", 1)[1].split("\n    mutants-gate:\n", 1)[0]
        self.assertIn("if: matrix.previous != ''", mutation_job)
        self.assertIn("name: mutation-report-${{ matrix.name }}\n                  run-id: ${{ matrix.previous }}", mutation_job)
        self.assertIn("path: target/previous-mutation-report", mutation_job)
        self.assertIn("--previous-report target/previous-mutation-report", mutation_job)
        self.assertIn("actions: read", mutation_job)
        plan_job = workflow.split("\n    plan:\n", 1)[1].split("\n    coverage:\n", 1)[0]
        self.assertIn('--repository "$GITHUB_REPOSITORY" --run "$GITHUB_RUN_ID"', plan_job)
        self.assertIn("actions: read", plan_job)

    def test_movies_keeps_no_surviving_mutant_exception_rows(self) -> None:
        rows = [line for line in tool_file("test/resources/mutants-exceptions.tsv").splitlines()
                if line.strip() and not line.startswith("#")]
        self.assertEqual(rows, [])


def production_defs_named(names: Tuple[str, ...]) -> List[str]:
    """`<file>: <name>` of every `def <name>(` in a production Scala source ."""
    found: List[str] = []
    pattern = re.compile(r"\bdef (" + "|".join(names) + r")\b")
    for module in code_reports.PRODUCTION_MODULES + ("geodata", "testkit", "itkit"):
        top = os.path.join(code_reports.TOOLS, module, "src", "main", "scala")
        for root, _, files in os.walk(top):
            for name in sorted(files):
                path = os.path.join(root, name)
                if name.endswith(".scala"):
                    with open(path, encoding="utf-8") as f:
                        found += [f"{os.path.relpath(path, code_reports.TOOLS)}: {m.group(1)}" for m in pattern.finditer(f.read())]
    return sorted(found)


class PlacementTest(unittest.TestCase):
    """Code reports run 52017996763 (2026-12-26): three mutation rows at once held both movies-measure runners for ~9 h, and
    library parity queued 5 h behind them. One row at a time (above), and none beside the coverage job: one runner at most."""

    def test_the_mutation_rows_start_after_coverage_whatever_it_answered(self) -> None:
        mutation = job_block(workflow_text(), "mutation")
        self.assertIn("needs: [plan, coverage]\n", mutation)
        self.assertIn("if: ${{ !cancelled() && needs.plan.outputs.mutation == 'true' }}", mutation)


class PlanTest(unittest.TestCase):
    def test_a_scheduled_run_writes_both_reports_over_every_module(self) -> None:
        every = list(code_reports.PRODUCTION_MODULES)
        self.assertEqual(code_reports.plan("", []), ["coverage=true", "mutation=true", f"coverage-modules={','.join(every)}",
                                                     f"mutation-rows={json.dumps(code_reports.mutation_rows(every))}",
                                                     "mutation-level=operator", "coverage-gate=true", "mutation-gate=true"])

    def test_a_dispatch_narrows_the_reports_and_the_modules_in_the_build_order(self) -> None:
        self.assertEqual(code_reports.plan("mutation", ["http", "base"]),
                         ["coverage=false", "mutation=true", "coverage-modules=base,http",
                          'mutation-rows=[{"module": "base", "shard": "", "name": "base", "previous": ""}, '
                          '{"module": "http", "shard": "", "name": "http", "previous": ""}]', "mutation-level=operator",
                          "coverage-gate=false",
                          "mutation-gate=false"])

    def test_a_shard_named_alone_is_its_one_row_and_no_gate(self) -> None:
        lines = code_reports.plan("mutation", ["identity-2of12"])
        self.assertIn("coverage-modules=identity", lines)
        self.assertIn('mutation-rows=[{"module": "identity", "shard": "2/12", "name": "identity-2of12", "previous": ""}]',
                      lines)
        self.assertEqual(lines[-2:], ["coverage-gate=false", "mutation-gate=false"])
        self.assertEqual(code_reports.plan("mutation", ["identity", "identity-2of12"]), code_reports.plan("mutation", ["identity"]))

    def test_each_row_reads_the_report_of_the_newest_earlier_run_that_kept_one(self) -> None:
        def listing(*artifacts: Tuple[int, str, bool]) -> object:
            return {"artifacts": [{"workflow_run": {"id": run}, "created_at": at, "expired": expired}
                                  for run, at, expired in artifacts]}
        query = "repos/o/r/actions/artifacts?name=mutation-report-{}&per_page=20"
        gh = InMemoryGh(api={
            query.format("base"): listing((7, "2026-12-01T00:00:00Z", False), (8, "2026-12-08T00:00:00Z", False),
                                          (9, "2026-12-28T00:00:00Z", False)),  # 9: this run's own, from a re-run
            query.format("identity-2of12"): listing((5, "2026-12-20T00:00:00Z", False), (6, "2026-12-21T00:00:00Z", True)),
            query.format("http"): listing()})
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = code_reports.main(["plan", "--reports", "mutation", "--modules", "base,http,identity-2of12",
                                      "--repository", "o/r", "--run", "9"], Files.in_memory(), gh, {})
        self.assertEqual(code, 0)
        rows = json.loads(next(l for l in out.getvalue().splitlines() if l.startswith("mutation-rows="))[len("mutation-rows="):])
        self.assertEqual({r["name"]: r["previous"] for r in rows}, {"base": "8", "http": "", "identity-2of12": "5"})
        unread = InMemoryGh()  # a listing gh cannot answer is no previous report, never a failed plan
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(code_reports.main(["plan", "--reports", "mutation", "--modules", "base",
                                                "--repository", "o/r", "--run", "9"], Files.in_memory(), unread, {}), 0)

    def test_identity_is_a_row_a_shard_and_every_other_module_one_row(self) -> None:
        rows = code_reports.mutation_rows(["base", "identity"])
        self.assertEqual([r["name"] for r in rows], ["base"] + [f"identity-{i}of12" for i in range(1, 13)])
        self.assertEqual([r["shard"] for r in rows], [""] + [f"{i}/12" for i in range(1, 13)])
        self.assertEqual({r["module"] for r in rows[1:]}, {"identity"})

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
