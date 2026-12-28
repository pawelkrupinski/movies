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
import io
import json
import os
import sys
import unittest
from typing import Any, Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mutation_changed  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_git import InMemoryGitRepo  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402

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
        self.assertEqual(json.loads(planned["selection"]), {"base": [BASE_FILE], "identity": [IDENTITY_FILE]})
        self.assertEqual(planned["integration"], "true")  # identity mutates under its integration suites: Mongo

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
                         {"base": [BASE_FILE], "http": ["http/src/main/scala/F0.scala", "http/src/main/scala/F1.scala"]})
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


if __name__ == "__main__":
    unittest.main()
