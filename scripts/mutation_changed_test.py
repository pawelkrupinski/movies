#!/usr/bin/env python3
"""scripts/mutation-changed (mutation_changed.py) over an in-memory git graph, a recording runner and in-memory files.
The plan: only changed, added or renamed production Scala of a module the weekly run mutates is selected (deleted
files, test trees, geodata and non-Scala never), at most --max-files of it, the rest named; the base is the newest
successful run's head that is an ancestor of the head (pushes queued behind a run collapse into one), else the
fallback; no Scala changed is run=false. The run: Stryker a module at a time over its selected files with the weekly
run's settings, the survivors per file summarised, annotated and written; a module whose sbt failed exits 1.
Run: python3 scripts/mutation_changed_test.py"""
from __future__ import annotations

import contextlib
import datetime
import io
import json
import os
import sys
import unittest
from typing import Any, Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import code_reports  # noqa: E402
import mutation_changed  # noqa: E402
import mutation_narrowing  # noqa: E402
import mutation_yield  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_git import InMemoryGitRepo  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402
from vcs.tool_github import InMemoryGh  # noqa: E402

BASE_FILE = "base/src/main/scala/tools/Text.scala"
IDENTITY_FILE = "identity/src/main/scala/services/identity/Rule.scala"


def mutant(status: str, line: int, mutator: str = "EqualityOperator", replacement: str = "!=") -> Mapping[str, Any]:
    return {"status": status, "mutatorName": mutator, "replacement": replacement,
            "location": {"start": {"line": line, "column": 1}, "end": {"line": line, "column": 9}}}


def report(files: Mapping[str, Sequence[Mapping[str, Any]]]) -> str:
    return json.dumps({"files": {path: {"mutants": list(ms)} for path, ms in files.items()}})


class Stryker(RecordingRunner):
    """Each `<module>/stryker` run writes the next of `reports` as a fresh report.json; `fail` modules exit 1."""

    def __init__(self, files: Files, reports: Sequence[str], fail: Sequence[str] = ()) -> None:
        super().__init__()
        self.files, self.reports, self.fail = files, list(reports), set(fail)

    def ran(self, command: Command) -> int:
        stryker = [a for a in command.argv if a.endswith("/stryker")]
        if not stryker:
            return 0
        module = stryker[0].split("/")[0]
        if module in self.fail:
            return 1
        self.files.write_text(f"target/stryker4s-report/{len(self.commands):04d}/report.json", self.reports.pop(0))
        return 0

    def stryker_runs(self) -> List[List[str]]:
        return [list(c.argv) for c in self.commands if c.argv[-1].endswith("/stryker")]


class Downloading(Stryker):
    """A Stryker whose `gh run download` of an artifact `artifacts` names writes its report.json; others download none."""

    def __init__(self, files: Files, reports: Sequence[str], artifacts: Mapping[str, str]) -> None:
        super().__init__(files, reports)
        self.artifacts = dict(artifacts)

    def ran(self, command: Command) -> int:
        if command.argv[:3] == ["gh", "run", "download"]:
            found = [self.artifacts[a] for a in command.argv if a in self.artifacts]
            for text in found:
                self.files.write_text(f"{command.argv[-1]}/stryker4s-report/2026-12-21/report.json", text)
            return 0
        return super().ran(command)


def run_tool(argv: Sequence[str], files: Files, runner: RecordingRunner, git: InMemoryGitRepo,
             runs: Optional[List[Dict[str, Any]]] = None) -> Tuple[int, List[str]]:
    out = io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
        code = mutation_changed.main(list(argv), files, runner, git, lambda: runs, {})
    return code, out.getvalue().splitlines()


def outputs(lines: Sequence[str]) -> Dict[str, str]:
    return dict(line.split("=", 1) for line in lines)


class PlanTest(unittest.TestCase):
    def setUp(self) -> None:
        self.git = InMemoryGitRepo()
        self.root = self.git.commit({BASE_FILE: "a", "base/src/test/scala/TextSpec.scala": "t",
                                     "geodata/src/main/scala/Geo.scala": "g", "docs/x.md": "d",
                                     "web/src/main/scala/Gone.scala": "x"}, "root")

    def plan(self, head: str, *argv: str, runs: Optional[List[Dict[str, Any]]] = None) -> Dict[str, str]:
        code, lines = run_tool(["plan", "--head", head, *argv], Files.in_memory(), RecordingRunner(), self.git, runs)
        self.assertEqual(code, 0)
        return outputs(lines)

    def test_only_changed_production_scala_of_a_mutated_module_is_selected(self) -> None:
        head = self.git.commit({BASE_FILE: "b", IDENTITY_FILE: "new", "base/src/test/scala/TextSpec.scala": "t2",
                                "geodata/src/main/scala/Geo.scala": "g2", "docs/x.md": "d2",
                                "web/src/main/scala/Gone.scala": None, "web/src/main/resources/a.conf": "c"}, "change")
        planned = self.plan(head, "--base", self.root)
        self.assertEqual(planned["run"], "true")
        self.assertEqual(planned["range"], f"{self.root}..{head}")
        self.assertEqual(json.loads(planned["selection"]), {"base": [f"{BASE_FILE}:1-1"], "identity": [IDENTITY_FILE]})
        self.assertEqual(planned["integration"], "true")  # identity mutates under its integration suites: Mongo

    def test_a_modified_file_is_mutated_at_its_added_and_modified_line_ranges_alone_a_new_one_whole_a_deletion_only_not_at_all(self) -> None:
        lines = [f"l{i}" for i in range(1, 31)]
        edited = [*lines[:4], "CHANGED", *lines[5:19], "ADDED A", "ADDED B", *lines[19:25], *lines[26:]]
        trimmed = [*lines[:10], *lines[12:]]
        root = self.git.commit({BASE_FILE: "\n".join(lines), "http/src/main/scala/Trim.scala": "\n".join(lines)}, "base")
        head = self.git.commit({BASE_FILE: "\n".join(edited), "http/src/main/scala/Trim.scala": "\n".join(trimmed),
                                IDENTITY_FILE: "a\nb"}, "edit")
        planned = self.plan(head, "--base", root)
        # lines 5; 20-21 (added); the deleted line 26 of the old file adds none
        self.assertEqual(json.loads(planned["selection"]), {"base": [f"{BASE_FILE}:5-5", f"{BASE_FILE}:20-21"],
                                                            "identity": [IDENTITY_FILE]})
        self.assertEqual(planned["why"], "2 changed production Scala file(s)")

    def test_no_production_scala_changed_runs_nothing(self) -> None:
        head = self.git.commit({"docs/x.md": "d2", "base/src/test/scala/TextSpec.scala": "t2"}, "docs")
        planned = self.plan(head, "--base", self.root)
        self.assertEqual((planned["run"], planned["selection"]), ("false", "{}"))
        self.assertEqual(planned["why"], "no production Scala changed")

    def test_past_the_cap_the_rest_is_named_and_left_to_the_weekly_run(self) -> None:
        many = {f"http/src/main/scala/F{i}.scala": "x" for i in range(4)}
        head = self.git.commit({**many, BASE_FILE: "b"}, "many")
        planned = self.plan(head, "--base", self.root, "--max-files", "3")
        self.assertEqual(json.loads(planned["selection"]),
                         {"base": [f"{BASE_FILE}:1-1"], "http": ["http/src/main/scala/F0.scala", "http/src/main/scala/F1.scala"]})
        self.assertEqual(planned["integration"], "false")
        self.assertIn("2 more left to the weekly run: http/src/main/scala/F2.scala http/src/main/scala/F3.scala",
                      planned["why"])

    def test_the_base_is_the_newest_successful_run_that_is_an_ancestor(self) -> None:
        covered = self.git.commit({BASE_FILE: "b"}, "covered")
        head = self.git.commit({IDENTITY_FILE: "new"}, "next")
        runs = [{"headSha": "f" * 40, "conclusion": "success"}, {"headSha": head, "conclusion": "failure"},
                {"headSha": covered, "conclusion": "success"}, {"headSha": self.root, "conclusion": "success"}]
        planned = self.plan(head, "--fallback", self.root, runs=runs)
        self.assertEqual(planned["range"], f"{covered}..{head}")
        self.assertEqual(json.loads(planned["selection"]), {"identity": [IDENTITY_FILE]})

    def test_without_a_covered_run_the_fallback_is_the_base(self) -> None:
        head = self.git.commit({BASE_FILE: "b"}, "first")
        self.assertEqual(self.plan(head, "--fallback", self.root, runs=None)["range"], f"{self.root}..{head}")

    def test_an_unknown_base_runs_nothing(self) -> None:
        head = self.git.commit({BASE_FILE: "b"}, "first")
        planned = self.plan(head, "--fallback", "0" * 40)
        self.assertEqual((planned["run"], planned["why"]), ("false", "no base to diff against"))


def covered_report(files: Mapping[str, Sequence[str]], extra: Sequence[str] = ()) -> str:
    """A report.json whose mutants of each file are covered by the given suites (the fork's test file keys), the `extra`
    suites covering nothing."""
    suites = sorted({s for ss in files.values() for s in ss} | set(extra))
    ids = {suite: str(i) for i, suite in enumerate(suites)}
    test_files = {suite.replace(".", "/") + ".scala": {"tests": [{"id": ids[suite], "name": "t"}]} for suite in suites}
    return json.dumps({"testFiles": test_files, "files": {
        path: {"mutants": [{**mutant("Killed", 1), "coveredBy": [ids[s] for s in ss]}]}
        for path, ss in files.items()}})


class NarrowedSpecsTest(unittest.TestCase):
    """Run 52438186394: the initial test run of 2302 tests took 182 s of a 370 s run for 3 mutants. The earlier weekly
    report says which suites cover each file: only those run, plus the tests the range changed; a file no report holds
    widens the run to every spec."""

    def test_a_test_source_s_top_level_classes_and_objects_are_its_suites_under_its_chained_packages(self) -> None:
        source = "package services\npackage identity\n\nimport x.Y\n\nfinal class ASpec extends AnyFunSuite {\n  class Inner\n}\nobject AHelpers\ntrait Mixin\n"
        self.assertEqual(mutation_narrowing.declared_suites(source), ["services.identity.ASpec", "services.identity.AHelpers"])

    def test_the_changed_test_and_integration_sources_of_a_production_module_give_their_suites(self) -> None:
        sources = {"identity/src/it/scala/MongoSpec.scala": "package services.identity\nclass MongoSpec",
                   "identity/src/test/scala/services/identity/RuleSpec.scala": "package services.identity\nclass RuleSpec",
                   "identity/src/main/scala/services/identity/Rule.scala": "package services.identity\nclass Rule",
                   "testkit/src/main/scala/tools/Kit.scala": "package tools\nclass Kit"}
        self.assertEqual(mutation_narrowing.changed_tests(sorted(sources), sources.get),
                         {"identity": ["services.identity.MongoSpec", "services.identity.RuleSpec"]})

    def test_the_suites_covering_every_selected_file_and_the_changed_ones_are_run(self) -> None:
        shard = covered_report({IDENTITY_FILE: ["services.identity.RuleSpec", "services.identity.WideSpec"],
                                "identity/src/main/scala/Other.scala": ["services.identity.OtherSpec"]}, ["services.identity.NoneSpec"])
        narrowing = mutation_narrowing.narrowed([f"{IDENTITY_FILE}:3-4"], [shard], ["services.identity.NewSpec"])
        self.assertEqual(narrowing.suites, ("services.identity.NewSpec", "services.identity.RuleSpec", "services.identity.WideSpec"))

    def test_a_file_no_report_holds_or_none_covers_widens_the_run_to_every_spec(self) -> None:
        shard = covered_report({IDENTITY_FILE: ["services.identity.RuleSpec"], "identity/src/main/scala/Bare.scala": []})
        for entries in (["identity/src/main/scala/New.scala"], ["identity/src/main/scala/Bare.scala"]):
            narrowing = mutation_narrowing.narrowed([IDENTITY_FILE, *entries], [shard], ["services.identity.NewSpec"])
            self.assertEqual(narrowing.suites, ())
            self.assertIn(entries[0], narrowing.note)

    def test_the_plan_names_every_shard_row_of_the_selected_files_and_the_changed_suites(self) -> None:
        files = Files.in_memory()
        other = "identity/src/main/scala/Other.scala"
        files.write_text(code_reports.SHARD_FILE, f"identity\t7\t{IDENTITY_FILE}\nidentity\t3\t{other}\n")
        query = "repos/o/r/actions/artifacts?name=mutation-report-{}&per_page=20"

        def listing(run: int) -> object:
            return {"artifacts": [{"workflow_run": {"id": run}, "created_at": "2026-12-21T00:00:00Z", "expired": False}]}
        git = InMemoryGitRepo()
        root = git.commit({"README": "r"}, "root")
        head = git.commit({IDENTITY_FILE: "i", other: "o", "identity/src/test/scala/RuleSpec.scala": "package s\nclass RuleSpec"},
                          "change")
        gh = InMemoryGh(api={query.format("identity-7of12"): listing(42), query.format("identity-3of12"): listing(43)})
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = mutation_changed.main(["plan", "--head", head, "--base", root, "--repository", "o/r", "--run", "9"],
                                         files, gh, git, lambda: None, {})
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(outputs(out.getvalue().splitlines())["coverage"]),
                         {"identity": {"rows": [{"name": "identity-3of12", "run": "43"}, {"name": "identity-7of12", "run": "42"}],
                                       "tests": ["s.RuleSpec"]}})

    def test_the_run_downloads_the_rows_and_hands_the_fork_the_covering_suites_alone(self) -> None:
        files = Files.in_memory()
        shard = covered_report({IDENTITY_FILE: ["services.identity.RuleSpec"]})

        runner = Downloading(files, [report({})], {"mutation-report-identity-7of12": shard})
        coverage = json.dumps({"identity": {"rows": [{"name": "identity-7of12", "run": "42"}], "tests": ["s.NewSpec"]}})
        code, lines = run_tool(["run", "--selection", json.dumps({"identity": [IDENTITY_FILE]}), "--sbt", "sbt", "--log", "/log",
                                "--out", "out", "--coverage", coverage, "--repository", "o/r"], files, runner, InMemoryGitRepo())
        self.assertEqual(code, 0)
        downloads = [c.argv for c in runner.commands if c.argv[:3] == ["gh", "run", "download"]]
        self.assertEqual(downloads, [["gh", "run", "download", "42", "--repo", "o/r", "-n", "mutation-report-identity-7of12",
                                      "-D", "target/coverage-reports/identity-7of12"]])
        line = next(a for a in runner.stryker_runs()[0] if "strykerTestFilter" in a)
        self.assertTrue(line.endswith('"!services.identity.agreement.RoundAllocationBudgetsSpec", "s.NewSpec", "services.identity.RuleSpec")'))
        self.assertIn("specs run: identity 2 spec(s): the earlier coverage of the selected files and 1 changed", lines)

    def test_without_coverage_every_spec_runs(self) -> None:
        files = Files.in_memory()
        runner = Stryker(files, [report({})])
        code, lines = run_tool(["run", "--selection", json.dumps({"base": [BASE_FILE]}), "--sbt", "sbt", "--log", "/log",
                                "--out", "out"], files, runner, InMemoryGitRepo())
        self.assertEqual(code, 0)
        self.assertIn("set base/strykerTestFilter := Seq()", runner.stryker_runs()[0])
        self.assertIn("specs run: base every spec", lines)


class PreviousReportTest(unittest.TestCase):
    """The weekly run hands each row's newest earlier report to the fork (killer-first order); the changed-files run does the
    same for the modules it mutates, through the weekly run's own lookup (code_reports.previous_runs)."""

    def test_the_plan_names_each_selected_module_s_newest_other_run_a_sharded_one_by_the_shard_holding_its_files(self) -> None:
        files = Files.in_memory()
        files.write_text(code_reports.SHARD_FILE, f"identity\t7\t{IDENTITY_FILE}\nidentity\t3\tidentity/src/main/scala/Other.scala\n")
        query = "repos/o/r/actions/artifacts?name=mutation-report-{}&per_page=20"

        def listing(run: int) -> object:
            return {"artifacts": [{"workflow_run": {"id": run}, "created_at": "2026-12-21T00:00:00Z", "expired": False}]}
        git = InMemoryGitRepo()
        root = git.commit({"README": "r"}, "root")
        head = git.commit({BASE_FILE: "a", IDENTITY_FILE: "i", "web/src/main/scala/W.scala": "w"}, "change")
        gh = InMemoryGh(api={query.format("base"): listing(41), query.format("identity-7of12"): listing(42),
                             query.format("web"): {"artifacts": []}})
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = mutation_changed.main(["plan", "--head", head, "--base", root, "--repository", "o/r", "--run", "9"],
                                         files, gh, git, lambda: None, {})
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(outputs(out.getvalue().splitlines())["previous"]),
                         {"base": {"name": "base", "run": "41"}, "identity": {"name": "identity-7of12", "run": "42"}})

    def test_the_run_downloads_each_module_s_report_and_hands_it_to_the_fork_one_missing_loses_only_the_order(self) -> None:
        files = Files.in_memory()

        runner = Downloading(files, [report({}), report({})], {"mutation-report-base": report({})})
        previous = json.dumps({"base": {"name": "base", "run": "41"}, "identity": {"name": "identity-7of12", "run": "42"}})
        code, _ = run_tool(["run", "--selection", json.dumps({"base": [BASE_FILE], "identity": [IDENTITY_FILE]}), "--sbt", "sbt",
                            "--log", "/log", "--out", "out", "--previous", previous, "--repository", "o/r"],
                           files, runner, InMemoryGitRepo())
        self.assertEqual(code, 0)
        downloads = [c.argv for c in runner.commands if c.argv[:3] == ["gh", "run", "download"]]
        self.assertEqual([d[3] for d in downloads], ["41", "42"])
        base, identity = runner.stryker_runs()
        self.assertIn('set base/strykerPreviousReport := file("/work/target/previous-mutation-report/base/stryker4s-report/'
                      '2026-12-21/report.json")', base)
        self.assertFalse([a for a in identity if "strykerPreviousReport" in a])


class RunTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.files.write_text("target/stryker4s-report/0000-old/report.json", report({"old.scala": [mutant("Survived", 1)]}))

    def run_selection(self, runner: Stryker, selection: Mapping[str, List[str]]) -> Tuple[int, List[str]]:
        return run_tool(["run", "--selection", json.dumps(selection), "--sbt", "sbt", "--log", "/log", "--out", "out"],
                        self.files, runner, InMemoryGitRepo())

    def test_each_module_mutates_only_its_selected_files_with_the_weekly_settings(self) -> None:
        runner = Stryker(self.files, [report({}), report({})])
        self.assertEqual(self.run_selection(runner, {"identity": [IDENTITY_FILE], "base": [BASE_FILE]})[0], 0)
        base, identity = runner.stryker_runs()
        self.assertIn(f'set base/strykerMutate := Seq("{BASE_FILE}")', base)
        self.assertIn(f'set identity/strykerMutate := Seq("{IDENTITY_FILE}")', identity)
        self.assertTrue(any("IncrementalWholeEquivalenceSpec" in a for a in identity))  # the weekly run's excluded specs
        self.assertTrue(any(a.startswith("set identity / Test / testGrouping") for a in identity))  # its it suites

    def test_survivors_are_summarised_annotated_and_written_per_file_old_reports_ignored(self) -> None:
        runner = Stryker(self.files, [report({BASE_FILE: [mutant("Killed", 3), mutant("Survived", 9),
                                                          mutant("NoCoverage", 4, "BooleanLiteral", "false")]})])
        code, lines = self.run_selection(runner, {"base": [BASE_FILE]})
        self.assertEqual(code, 0)
        self.assertEqual(lines[0], f"::warning file={BASE_FILE},line=4,title=surviving mutants::2 surviving mutant(s), "
                                   "first: BooleanLiteral -> false")
        self.assertIn("mutants: Killed 1, NoCoverage 1, Survived 1", lines)
        self.assertIn(f"| {BASE_FILE} | 2 |", lines)
        self.assertFalse([line for line in lines if "old.scala" in line])
        self.assertEqual(self.files.read_text("out/survivors.tsv"),
                         f"{BASE_FILE}\t4\tNoCoverage\tBooleanLiteral\tfalse\n{BASE_FILE}\t9\tSurvived\tEqualityOperator\t!=\n")

    def test_a_range_entry_goes_to_the_fork_as_the_mutate_entry(self) -> None:
        runner = Stryker(self.files, [report({})])
        self.assertEqual(self.run_selection(runner, {"base": [f"{BASE_FILE}:5-5", f"{BASE_FILE}:20-21"]})[0], 0)
        self.assertIn(f'set base/strykerMutate := Seq("{BASE_FILE}:5-5", "{BASE_FILE}:20-21")', runner.stryker_runs()[0])

    def test_a_failed_module_exits_1_and_the_others_still_report(self) -> None:
        runner = Stryker(self.files, [report({IDENTITY_FILE: [mutant("Killed", 2)]})], fail=["base"])
        code, lines = self.run_selection(runner, {"base": [BASE_FILE], "identity": [IDENTITY_FILE]})
        self.assertEqual(code, 1)
        self.assertIn("**sbt failed or wrote no report for: base**", lines)
        self.assertIn("no surviving mutants", lines)

    def test_no_command_is_a_usage_error(self) -> None:
        self.assertEqual(run_tool([], self.files, RecordingRunner(), InMemoryGitRepo())[0], 2)


class WorkflowTest(unittest.TestCase):
    def test_the_run_queues_in_the_measure_lane_as_the_weekly_reports_do(self) -> None:
        # The owner, 2026-12-28 ("Run on movies-measure"): run 52293816875 sat 5 h queued on the explorer lane.
        root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        with open(os.path.join(root, ".github", "workflows", "mutation-changed.yml"), encoding="utf-8") as workflow:
            text = workflow.read()
        self.assertIn('run: scripts/ci/measure-lane.sh measure >> "$GITHUB_OUTPUT"', text)
        self.assertNotIn("measure-lane.sh explore", text)

    def test_the_workflow_looks_up_and_downloads_the_previous_reports(self) -> None:
        root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        with open(os.path.join(root, ".github", "workflows", "mutation-changed.yml"), encoding="utf-8") as workflow:
            text = workflow.read()
        self.assertIn('--repository "$GITHUB_REPOSITORY" --run "$GITHUB_RUN_ID"', text)
        self.assertIn("                      test/resources\n", text)
        self.assertIn("previous: ${{ steps.plan.outputs.previous }}", text)
        self.assertIn('--previous "$PREVIOUS" --repository "$GITHUB_REPOSITORY"', text)


    def test_the_speedups_are_on_unless_a_dispatch_turns_them_off(self) -> None:
        root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        with open(os.path.join(root, ".github", "workflows", "mutation-changed.yml"), encoding="utf-8") as workflow:
            text = workflow.read()
        self.assertIn("COVERAGE: ${{ inputs.narrow-tests != 'no' && needs.plan.outputs.coverage || '' }}", text)
        self.assertIn("COMPILE: ${{ inputs.compile || 'kept' }}", text)
        self.assertIn('--coverage "$COVERAGE" --compile "$COMPILE"', text)
        self.assertIn("if: inputs.compile != 'fresh'", text)

class YieldTest(unittest.TestCase):
    """THE YIELD RULE: no pass while a young Code reports run is queued or running; a yielded run covers nothing."""
    NOW = datetime.datetime(2026, 12, 31, 12, 0, tzinfo=datetime.timezone.utc)

    def test_a_queued_or_running_young_full_run_is_yielded_to_and_nothing_else_is(self) -> None:
        young = "2026-12-30T12:00:00Z"
        for status in ("queued", "in_progress"):
            self.assertTrue(mutation_yield.should_yield([{"status": status, "createdAt": young}], self.NOW), status)
        self.assertFalse(mutation_yield.should_yield([{"status": "completed", "createdAt": young}], self.NOW))
        self.assertFalse(mutation_yield.should_yield([{"status": "in_progress", "createdAt": "2026-12-28T11:00:00Z"}], self.NOW))
        self.assertFalse(mutation_yield.should_yield(None, self.NOW))

    def test_the_plan_yields_but_a_dispatch_with_a_base_never_does(self) -> None:
        git = InMemoryGitRepo()
        root = git.commit({BASE_FILE: "a"}, "root")
        head = git.commit({BASE_FILE: "b"}, "change")
        edges = mutation_yield.Edges(lambda: [{"status": "in_progress", "createdAt": "2026-12-31T00:00:00Z"}],
                                       lambda _: False, lambda: self.NOW)
        def plan(*argv: str) -> Dict[str, str]:
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                mutation_changed.main(["plan", "--head", head, *argv], Files.in_memory(), RecordingRunner(), git,
                                      lambda: None, {}, edges)
            return outputs(out.getvalue().splitlines())
        self.assertEqual((plan("--fallback", root)["yield"], plan("--fallback", root)["run"]), ("true", "false"))
        self.assertEqual((plan("--base", root)["yield"], plan("--base", root)["run"]), ("false", "true"))

    def test_a_yielded_successful_run_does_not_move_the_next_base(self) -> None:
        runs = [{"conclusion": "success", "headSha": "new"}, {"conclusion": "success", "headSha": "old"}]
        self.assertEqual(mutation_changed.newest_covered(runs, lambda _: True, lambda r: r["headSha"] == "new"), "old")
        self.assertEqual(mutation_changed.newest_covered(runs, lambda _: True), "new")

    def test_the_workflow_marks_a_yield_and_runs_after_code_reports(self) -> None:
        with open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".github", "workflows",
                               "mutation-changed.yml")) as workflow:
            text = workflow.read()
        self.assertIn("workflows: [Code reports]", text)
        self.assertIn("    yielded:\n        needs: [plan]\n        if: needs.plan.outputs.yield == 'true'", text)


if __name__ == "__main__":
    unittest.main()
