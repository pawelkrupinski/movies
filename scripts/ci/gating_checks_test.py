#!/usr/bin/env python3
"""gating_checks.py: the registry's lint against scratch workflows, a red run's report-only verdict, and `prove`."""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import gating_checks as g  # noqa: E402

MAIN = """name: Main
jobs:
    ci:
        uses: ./.github/workflows/ci.yml
        with:
            lane: 'main-lane'
    timings:
        needs: [ci]
        runs-on: ubuntu-26.04
"""
CI = """name: CI
on:
    workflow_call:
jobs:
    test:
        name: test (${{ matrix.shard }})
        runs-on: ${{ inputs.lane || 'ubuntu-26.04' }}
    commit-rules:
        name: commit rules
        runs-on: ${{ inputs.lane || 'ubuntu-26.04' }}
"""
CONV = """name: Identity model convergence
jobs:
    preflight:
        runs-on: gate-lane
"""
TAKES = """name: Identity takes
jobs:
    preflight:
        runs-on: gate-lane
"""
HOOK = ('GATING_WORKFLOWS = ("Main", "Identity model convergence", "Identity takes")\n'
        'GATING_WORKFLOW_FILES = ("main.yml", "identity-model-convergence.yml", "identity-takes.yml")\n')
REGISTRY = """# the registry
kind\tworkflow\tname\tproven\tnote
workflow\tmain.yml\t-\t2722\tthe gate
workflow\tidentity-model-convergence.yml\t-\t2691\tthe gate
job\tmain.yml\tci\taggregate
job\tmain.yml\ttimings\taggregate
job\tmain.yml\ttest (heavy1)\t2722
job\tmain.yml\tcommit rules\tunproven\tborn today; owner: ci
job\tidentity-model-convergence.yml\tpreflight\t2691
workflow\tidentity-takes.yml\t-\tunproven\tborn 2026-11-08 (split from convergence); owner: convergence
job\tidentity-takes.yml\tpreflight\tunproven\tborn 2026-11-08; owner: convergence
"""
# a called workflow's jobs, named as the registry names them (github.com shows them under the caller's job)
CALLED = ('job\tidentity-model-convergence.yml\ttakes (germany)\t2691\n'
          'job\tidentity-model-convergence.yml\ttakes-drift-aa (germany)\tunproven\tborn today; owner: convergence\n')


def load_rows(text):
    with tempfile.NamedTemporaryFile("w", suffix=".tsv", delete=False) as f:
        f.write(text)
    rows = g.load(f.name)
    os.unlink(f.name)
    return rows


class Lint(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.root = self.dir.name
        self.write(".github/workflows/main.yml", MAIN)
        self.write(".github/workflows/ci.yml", CI)
        self.write(".github/workflows/identity-model-convergence.yml", CONV)
        self.write(".github/workflows/identity-takes.yml", TAKES)
        self.write("scripts/lib/pre_push_hook/pre_push_gate.py", HOOK)
        self.write(".github/gating-checks.tsv", REGISTRY)

    def tearDown(self):
        self.dir.cleanup()

    def write(self, path, text):
        full = os.path.join(self.root, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w") as f:
            f.write(text)

    def test_a_registry_in_step_with_the_workflows_is_clean(self):
        self.assertEqual(g.lint(self.root), [])

    def test_a_new_job_without_its_row_is_refused(self):
        self.write(".github/workflows/ci.yml", CI + "    e2e:\n        name: e2e (${{ matrix.shard }})\n        runs-on: ubuntu-26.04\n")
        problems = g.lint(self.root)
        self.assertEqual(len(problems), 1, problems)
        self.assertIn("'e2e (*)' has no row", problems[0])

    def test_a_matrix_job_without_a_name_is_named_off_its_vector(self):
        self.write(".github/workflows/ci.yml", CI + "    e2e:\n        runs-on: ubuntu-26.04\n        strategy:\n"
                   "            matrix:\n                shard: [ rest ]\n")
        problems = g.lint(self.root)
        self.assertEqual(len(problems), 1, problems)
        self.assertIn("'e2e (*)' has no row", problems[0])

    def test_a_new_job_lands_as_unproven_with_its_owner(self):
        self.write(".github/workflows/ci.yml", CI + "    e2e:\n        name: e2e (${{ matrix.shard }})\n        runs-on: ubuntu-26.04\n")
        self.write(".github/gating-checks.tsv", REGISTRY + "job\tmain.yml\te2e (rest)\tunproven\tborn today; owner: e2e\n")
        self.assertEqual(g.lint(self.root), [])
        self.write(".github/gating-checks.tsv", REGISTRY + "job\tmain.yml\te2e (rest)\tunproven\n")
        self.assertIn("says who owns it", " ".join(g.lint(self.root)))

    def test_a_row_naming_no_job_is_stale(self):
        self.write(".github/gating-checks.tsv", REGISTRY + "job\tmain.yml\tscript self-tests\t2700\n")
        self.assertIn("'script self-tests' names no job", " ".join(g.lint(self.root)))

    def test_a_new_gate_workflow_needs_a_row(self):
        self.write("scripts/lib/pre_push_hook/pre_push_gate.py", HOOK.replace('"identity-takes.yml")', '"identity-takes.yml", "recording.yml")'))
        self.assertIn("recording.yml gates pushes", " ".join(g.lint(self.root)))

    def test_a_hook_whose_gate_list_cannot_be_read_is_refused_not_passed(self):
        # an annotated GATING_WORKFLOW_FILES read as "no gate workflow", so no row was ever required of any
        self.write("scripts/lib/pre_push_hook/pre_push_gate.py",
                   'GATING_WORKFLOW_FILES: Tuple[str, ...] = ("main.yml", "identity-takes.yml")\n')
        self.write(".github/gating-checks.tsv", REGISTRY.replace("workflow\tidentity-takes.yml\t-\tunproven", "#"))
        self.assertIn("GATING_WORKFLOW_FILES", " ".join(g.lint(self.root)))

    def test_a_hook_whose_gate_list_has_another_shape_is_a_problem(self):
        self.write("scripts/lib/pre_push_hook/pre_push_gate.py", 'GATING_WORKFLOW_FILES = list(WORKFLOWS)\n')
        self.assertIn("no GATING_WORKFLOW_FILES", " ".join(g.lint(self.root)))

    def test_a_new_gate_workflow_lands_unproven_with_its_owner_and_reports(self):
        # Identity takes (2026-11-08): its row and its jobs' rows unproven until its first green run on main
        self.assertEqual(g.lint(self.root), [])
        self.write(".github/gating-checks.tsv", REGISTRY.replace("workflow\tidentity-takes.yml\t-\tunproven", "#"))
        self.assertIn("identity-takes.yml gates pushes", " ".join(g.lint(self.root)))

    def test_a_malformed_proven_is_refused(self):
        self.write(".github/gating-checks.tsv", REGISTRY.replace("\t2722\n", "\tyesterday\n", 1))
        self.assertIn("proven 'yesterday'", " ".join(g.lint(self.root)))


class ReportOnly(unittest.TestCase):
    rows = None

    def setUp(self):
        with tempfile.NamedTemporaryFile("w", suffix=".tsv", delete=False) as f:
            f.write(REGISTRY)
        self.rows = g.load(f.name)
        os.unlink(f.name)

    def verdict(self, *failed):
        jobs = [{"name": n, "conclusion": "failure"} for n in failed] + [{"name": "test (heavy1)", "conclusion": "success"}]
        return g.report_only(self.rows, "main.yml", jobs)

    def test_a_red_only_in_an_unproven_job_and_its_aggregates_reports(self):
        only, why = self.verdict("commit rules", "ci", "timings")
        self.assertTrue(only, why)
        self.assertIn("commit rules", why)

    def test_a_job_the_registry_does_not_know_gates(self):
        only, why = self.verdict("e2e (brand new)", "ci")
        self.assertFalse(only, why)
        self.assertIn("e2e (brand new)", why)

    def test_a_new_matrix_leg_with_no_row_gates_though_a_sibling_has_one(self):
        rows = load_rows(REGISTRY + CALLED)
        jobs = [{"name": "leg (xx) / takes-drift-aa (xx)", "conclusion": "failure"}]
        self.assertFalse(g.report_only(rows, "identity-model-convergence.yml", jobs)[0])

    def test_a_pattern_row_covers_every_leg_it_matches(self):
        pattern = {"kind": "job", "workflow": "main.yml", "name": "e2e (*)", "proven": "unproven", "note": "owner"}
        jobs = [{"name": "e2e (brand new)", "conclusion": "failure"}]
        self.assertTrue(g.report_only(self.rows + [pattern], "main.yml", jobs)[0])

    def test_a_proven_job_failing_gates(self):
        only, why = self.verdict("test (heavy1)", "commit rules", "ci")
        self.assertFalse(only)
        self.assertIn("test (heavy1)", why)

    def test_a_reusable_calls_job_is_read_by_its_own_name_under_githubs_caller_prefix(self):
        # github.com names a called workflow's job `<caller job> / <job>`; the registry names the job
        rows = load_rows(REGISTRY + CALLED)
        jobs = [{"name": "leg (germany) / takes (germany)", "conclusion": "failure"}]
        only, why = g.report_only(rows, "identity-model-convergence.yml", jobs)
        self.assertFalse(only, why)
        self.assertIn("leg (germany) / takes (germany)", why)
        jobs = [{"name": "leg (germany) / takes-drift-aa (germany)", "conclusion": "failure"}]
        self.assertTrue(g.report_only(rows, "identity-model-convergence.yml", jobs)[0])

    def test_aggregates_alone_gate(self):
        self.assertFalse(self.verdict("ci")[0])

    def test_the_same_job_name_in_another_workflow_is_not_this_ones(self):
        rows = self.rows + [{"kind": "job", "workflow": "identity-model-convergence.yml", "name": "commit rules", "proven": "2691"}]
        self.assertTrue(g.report_only(rows, "main.yml", [{"name": "commit rules", "conclusion": "failure"}])[0])

    def test_the_cli_exit_says_it(self):
        with tempfile.TemporaryDirectory() as d:
            os.makedirs(os.path.join(d, ".github"))
            with open(os.path.join(d, ".github/gating-checks.tsv"), "w") as f:
                f.write(REGISTRY)
            jobs = os.path.join(d, "jobs.json")
            with open(jobs, "w") as f:
                json.dump({"jobs": [{"name": "commit rules", "conclusion": "failure"}]}, f)
            run = lambda: subprocess.run([sys.executable, "-I", "-B", os.path.join(HERE, "gating_checks.py"), "report-only",
                                          "--root", d, "--workflow-file", "main.yml", "--jobs-json", jobs],
                                         capture_output=True, text=True).returncode
            self.assertEqual(run(), 0)
            with open(jobs, "w") as f:
                json.dump({"jobs": [{"name": "test (heavy1)", "conclusion": "failure"}]}, f)
            self.assertEqual(run(), 1)
            os.unlink(os.path.join(d, ".github/gating-checks.tsv"))
            self.assertEqual(run(), 2)


class Sync(unittest.TestCase):
    def setUp(self):
        self.root = tempfile.mkdtemp()
        for path, text in ((".github/workflows/main.yml", MAIN), (".github/workflows/ci.yml", CI),
                           (".github/workflows/identity-model-convergence.yml", CONV),
                           (".github/workflows/identity-takes.yml", TAKES), ("scripts/lib/pre_push_hook/pre_push_gate.py", HOOK),
                           (".github/gating-checks.tsv", REGISTRY)):
            full = os.path.join(self.root, path)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, "w") as f:
                f.write(text)

    def test_a_new_job_gets_an_unproven_row_and_a_vanished_one_loses_its_row(self):
        with open(os.path.join(self.root, ".github/gating-checks.tsv"), "a") as f:
            f.write("job\tmain.yml\tgone job\t2700\n")
        with open(os.path.join(self.root, ".github/workflows/main.yml"), "a") as f:
            f.write("    newjob:\n        runs-on: x\n")
        self.assertNotEqual(g.lint(self.root), [])
        changed = g.sync(self.root, "pat")
        self.assertIn("+ main.yml: newjob", changed)
        self.assertIn("- main.yml: gone job", changed)
        self.assertEqual(g.lint(self.root), [])
        row = [r for r in g.load(os.path.join(self.root, ".github/gating-checks.tsv")) if r["name"] == "newjob"][0]
        self.assertEqual((row["proven"], row["note"]), ("unproven", "added by gating_checks.py sync; owner: pat"))

    def test_the_sync_command_names_the_owner_it_is_given(self):
        with open(os.path.join(self.root, ".github/workflows/main.yml"), "a") as f:
            f.write("    newjob:\n        runs-on: x\n")
        self.assertEqual(g.main(["sync", "--root", self.root, "--owner", "pat"], {}), 0)
        self.assertIn("owner: pat", open(os.path.join(self.root, ".github/gating-checks.tsv")).read())

    def test_an_up_to_date_registry_is_left_alone(self):
        before = open(os.path.join(self.root, ".github/gating-checks.tsv")).read()
        self.assertEqual(g.sync(self.root, "pat"), [])
        self.assertEqual(open(os.path.join(self.root, ".github/gating-checks.tsv")).read(), before)


class Prove(unittest.TestCase):
    def test_a_green_run_proves_its_unproven_and_missing_jobs(self):
        with tempfile.NamedTemporaryFile("w", suffix=".tsv", delete=False) as f:
            f.write(REGISTRY)
        rows = g.load(f.name)
        jobs = [{"name": "commit rules", "conclusion": "success"}, {"name": "e2e (rest)", "conclusion": "success"},
                {"name": "test (heavy1)", "conclusion": "success"}, {"name": "flaky", "conclusion": "failure"}]
        changed = g.prove(rows, "main.yml", jobs, "2800")
        self.assertEqual(changed, ["commit rules", "e2e (rest)"])
        state = {(r["kind"], r["name"]): r["proven"] for r in rows}
        self.assertEqual(state[("job", "commit rules")], "2800")
        self.assertEqual(state[("job", "test (heavy1)")], "2722")
        self.assertNotIn(("job", "flaky"), state)
        g.save(f.name, rows)
        self.assertEqual(g.load(f.name)[-1]["name"], "e2e (rest)")
        os.unlink(f.name)

    def test_a_green_run_proves_a_called_jobs_row_by_its_own_name(self):
        # github.com's `leg (germany) / takes-drift-aa (germany)` proves the registry's `takes-drift-aa (germany)` row
        rows = load_rows(REGISTRY + CALLED)
        jobs = [{"name": "leg (germany) / takes-drift-aa (germany)", "conclusion": "success"}]
        self.assertEqual(g.prove(rows, "identity-model-convergence.yml", jobs, "1010"), ["takes-drift-aa (germany)"])
        names = [r["name"] for r in rows if r["workflow"] == "identity-model-convergence.yml"]
        self.assertNotIn("leg (germany) / takes-drift-aa (germany)", names)
        self.assertEqual(next(r for r in rows if r["name"] == "takes-drift-aa (germany)")["proven"], "1010")

    def test_a_workflow_path_proves_the_same_rows_as_its_file_name(self):
        with tempfile.TemporaryDirectory() as d:
            os.makedirs(os.path.join(d, ".github"))
            reg = os.path.join(d, ".github/gating-checks.tsv")
            open(reg, "w").write(REGISTRY)
            jobs = os.path.join(d, "jobs.json")
            json.dump({"jobs": [{"name": "commit rules", "conclusion": "success"}]}, open(jobs, "w"))
            rc = g.main(["prove", "--root", d, "--workflow-file", ".github/workflows/main.yml", "--jobs-json", jobs,
                         "--number", "2800"], {})
            self.assertEqual(rc, 0)
            rows = g.load(reg)
            self.assertEqual([r["workflow"] for r in rows if r["name"] == "commit rules"], ["main.yml"])
            self.assertEqual(next(r for r in rows if r["name"] == "commit rules")["proven"], "2800")


class PureDecisions(unittest.TestCase):
    def test_a_job_with_no_row_and_a_row_with_no_job_are_each_a_problem(self) -> None:
        rows = [{"kind": "job", "workflow": "main.yml", "name": "gone", "proven": "1", "note": "", "line": 1}]
        self.assertEqual(["main.yml: job 'ci' has no row: add it as `unproven` (with its owner) until a green run proves it",
                          "main.yml: row 'gone' names no job the workflow runs: remove it"],
                         g.job_row_problems("main.yml", ["ci"], rows))

    def test_the_gate_files_are_read_from_the_hooks_tuple_line(self) -> None:
        self.assertEqual(["a.yml", "b.yml"], g.gate_files_in('GATING_WORKFLOW_FILES: tuple = ("a.yml", "b.yml")\n'))
        self.assertEqual([], g.gate_files_in("nothing here"))

    def test_a_gate_file_with_no_workflow_row_is_a_problem_and_no_file_is_one_too(self) -> None:
        self.assertEqual(1, len(g._gate_workflow_problems(["main.yml"], [])))
        self.assertIn("no GATING_WORKFLOW_FILES", g._gate_workflow_problems([], [])[0])

    def test_the_registry_renders_under_the_comments_of_the_old_file(self) -> None:
        rows = [{"kind": "job", "workflow": "m.yml", "name": "ci", "proven": "7"}]
        self.assertEqual("# c\n" + g.HEADER + "\njob\tm.yml\tci\t7\n", g.rendered("# c\nold\n", rows))


class ParseRows(unittest.TestCase):
    def test_rows_carry_their_line_and_comments_blanks_and_the_header_are_skipped(self) -> None:
        rows = g.parse_rows("# c\n" + g.HEADER + "\n\njob\tmain.yml\tbuild\t12\tnote\nworkflow\tci.yml\tci\tunproven\n", "t.tsv")
        self.assertEqual([("job", "main.yml", "build", "12", "note", 4), ("workflow", "ci.yml", "ci", "unproven", "", 5)],
                         [(r["kind"], r["workflow"], r["name"], r["proven"], r["note"], r["line"]) for r in rows])

    def test_a_row_of_three_columns_is_refused_naming_its_file_and_line(self) -> None:
        with self.assertRaisesRegex(ValueError, r"t\.tsv:2: 3 column\(s\)"):
            g.parse_rows("job\ta\tb\tc\njob\ta\tb\n", "t.tsv")


class OverWorkflowTexts(unittest.TestCase):
    """The lint and the sync decide over workflow texts handed in by name: no checkout, no file."""
    MAIN = "jobs:\n    build:\n        name: build\n        runs-on: x\n    leg:\n        uses: ./.github/workflows/leg.yml\n"
    LEG = "jobs:\n    inner:\n        name: inner (${{ matrix.c }})\n        runs-on: x\n"

    def read(self, file):
        if file not in ("main.yml", "leg.yml"):
            raise FileNotFoundError(2, "No such file", file)
        return {"main.yml": self.MAIN, "leg.yml": self.LEG}[file]

    def test_a_called_workflows_jobs_are_the_callers_globs_too(self):
        self.assertEqual(["build", "leg", "inner (*)"], g.workflow_globs(self.read, "main.yml"))

    def test_sync_adds_an_unproven_row_per_missing_job_and_drops_a_stale_one(self):
        rows = [{"kind": "job", "workflow": "main.yml", "name": "gone", "proven": "proven", "note": ""}]
        saved = g.GATE_WORKFLOWS
        g.GATE_WORKFLOWS = ("main.yml",)
        try:
            changed = g.sync_rows(rows, self.read, "me")
        finally:
            g.GATE_WORKFLOWS = saved
        self.assertEqual(["- main.yml: gone", "+ main.yml: build", "+ main.yml: leg", "+ main.yml: inner (*)"], changed)
        self.assertEqual(["build", "leg", "inner (*)"], [r["name"] for r in rows])

    def test_an_unreadable_gate_workflow_is_a_problem_naming_it(self):
        self.assertEqual(["identity-takes.yml: cannot read it (No such file)"], g._job_problems(self.read, [], "identity-takes.yml"))

    def test_the_run_number_is_digits_or_none(self):
        self.assertEqual("12", g.number_of({"--number": "12"}))
        self.assertIsNone(g.number_of({"--number": "x1"}))
        self.assertIsNone(g.number_of({}))
        self.assertEqual("proven by #3: nothing new", g.proven_line("3", []))
        self.assertEqual("proven by #3: a, b", g.proven_line("3", ["a", "b"]))


if __name__ == "__main__":
    unittest.main()
