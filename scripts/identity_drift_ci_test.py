#!/usr/bin/env python3
"""scripts/identity-drift-ci, black-box, against a scratch repository and a fake gh: --for-red reads a red run's failed
takes-drift rows and dispatches only their countries and seeds; the verdict is the requested rows' own (a red row is
DRIFT RED, exit 1; every row green DRIFT CLEAN, exit 0; a row that never ran NO VERDICT, exit 2); a partial fix is DRIFT
PROGRESS, one row worse refutes it; --against main holds every row to main's newest decided run (DRIFT NOT WORSE);
--profile, --countries, --seeds and --lane become the dispatch's inputs; github.com's nested job names are read; a red
that failed no drift row has nothing to judge (exit 0, no dispatch). Ported from identity-drift-ci-test.sh, case for
case and in its order (each step builds on the state the one before left). The same cases hold the shell tool and its
Python rewrite (cli_harness.tool_path)."""
from __future__ import annotations

import json
import os
import shutil
import sys
import tempfile
import unittest
from typing import Any, Dict, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOL = cli_harness.tool_path("scripts/identity_drift_ci.py", "scripts/identity-drift-ci")
RECORDED_JOBS = os.path.join(cli_harness.ROOT, "scripts/ci/testdata/github-drift-run-41250027249-jobs.json")
# gh answering from $FAKE_STATE: runs.json (run list), jobs-<id>.json (run view --json jobs), status-<id> / number-<id>
# (run view --json status / number), --jq applied through jq as gh does; `workflow run` notes its arguments and lists
# the dispatched run as 900 (on the commit FAKE_TIP names); `run download` lays each row's artifact
GH = r'''
import shutil, subprocess
state = env["FAKE_STATE"]
joined = " " + " ".join(argv) + " "
jq = argv[argv.index("--jq") + 1] if "--jq" in argv else None
def answer(text):
    if jq:
        done = subprocess.run(["jq", "-r", jq], input=text, capture_output=True, text=True)
        sys.stdout.write(done.stdout); sys.stderr.write(done.stderr); exit(done.returncode)
    sys.stdout.write(text); exit(0)
def read(name):
    with open(os.path.join(state, name)) as f:
        return f.read().strip()
verb = " ".join(argv[:2])
if verb == "workflow run":
    with open(os.path.join(state, "dispatches"), "a") as f:
        f.write(" ".join(argv) + "\n")
    with open(os.path.join(state, "runs-dispatched.json"), "w") as f:
        f.write(json.dumps([{"databaseId": 900, "number": 600, "headSha": env["FAKE_TIP"], "createdAt": "2999-01-01T00:00:00Z"}]))
    exit(0)
if verb == "run list":
    answer(read("runs-dispatched.json" if " --event " in joined else "runs.json"))
if verb == "run view":
    run = argv[2]
    if " jobs" in joined:
        answer(read(f"jobs-{run}.json"))
    if " number" in joined:
        answer(json.dumps({"number": int(read(f"number-{run}"))}))
    answer(json.dumps({"status": read(f"status-{run}")}))
if verb == "run download":
    target = argv[argv.index("--dir") + 1]
    source = os.path.join(state, f"artifacts-{argv[2]}")
    for name in sorted(os.listdir(source)) if os.path.isdir(source) else []:
        shutil.copytree(os.path.join(source, name), os.path.join(target, name), dirs_exist_ok=True)
    exit(0)
exit(1)
'''


class IdentityDriftCiTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.origin, self.checkout = self.origin_and_checkout()
        self.write("repo/.github/workflows/country-convergence-leg.yml", "drift-only: true\n")
        self.write("repo/.github/workflows/identity-takes.yml", "name: Identity takes\n")
        self.write("repo/scripts/ci/.keep", "")
        self.git(self.checkout, "add", "-A")
        self.git(self.checkout, "commit", "-qm", "main")
        self.git(self.checkout, "push", "-q", "origin", "main")
        self.tip = self.git(self.checkout, "rev-parse", "HEAD")
        self.dispatched_tip = self.tip  # the commit the fake's dispatched run names, whatever is pushed later
        self.state = self.path("state")
        os.makedirs(self.state)
        self.gh = self.fakes.program("gh", GH)

    # ── the fixture ─────────────────────────────────────────────────────────────────────────

    def drift(self, name: str, *flags: str) -> int:
        """One run of the tool from the checkout: its exit; stdout in self.stdout[name], stderr in self.stderr[name]."""
        done = self.run_tool("--head", self.tip, "--out", self.path(f"out-{name}"), *flags, cwd=self.checkout, env={
            "KINOWO_GH": self.gh, "KINOWO_IDENTITY_CACHE": self.path("cache"), "IDENTITY_MEASURE_REMOTE": "origin",
            "HOME": self.work, "IDENTITY_DRIFT_FIRST_WAIT": "0", "DISPATCH_FIND_SECONDS": "5", "FAKE_STATE": self.state,
            "FAKE_TIP": self.dispatched_tip})
        self.out, self.err = done.stdout, done.stderr
        return done.code

    def last(self) -> str:
        return self.out.rstrip("\n").split("\n")[-1]

    def jobs(self, run: int, *rows: str) -> None:
        """Each row `name:status:conclusion`, or `...@group` for a takes-drift row whose step names its seed group."""
        jobs = []
        for row in rows:
            row, _, group = row.partition("@")
            job: Dict[str, Any] = dict(zip(("name", "status", "conclusion"), row.rsplit(":", 2)))
            job["steps"] = [{"name": f"Name the drift row's seeds (seed group {group})"}] if group else []
            jobs.append(job)
        self.write(f"state/jobs-{run}.json", json.dumps({"jobs": jobs}))

    def artifact(self, run: int, cc: str, divergences: int, flips: int, seed: Optional[int] = None) -> None:
        """The row's artifact as identity-drift-check leaves it (a `seed` file naming what it replayed)."""
        directory = f"state/artifacts-{run}/identity-drift-{cc}-takes-drift"
        shutil.rmtree(self.path(directory), ignore_errors=True)
        if seed is not None:
            self.write(f"{directory}/seed", f"{seed}\n")
            self.write(f"{directory}/reproduce.txt", f"IdentityDrift {cc} --seed {seed}\n")
        self.write(f"{directory}/verdict.txt", f"{divergences} divergence(s) from a whole resolve and {flips} flip(s) on "
                                               "the way, beyond the allow-lists\n")
        self.write(f"{directory}/report.txt", f"## {cc}: 1 divergence(s), 0 allow-listed\n      Cinema|Film  a -> b\n")

    def runs(self, *runs: str) -> None:
        self.write("state/runs.json", "[" + ", ".join(runs) + "]")

    def dispatches(self) -> str:
        return self.read("state/dispatches") if os.path.exists(self.path("state/dispatches")) else ""

    def no_dispatches(self) -> None:
        if os.path.exists(self.path("state/dispatches")):
            os.remove(self.path("state/dispatches"))

    def dispatched(self, ending: str) -> bool:
        return any(line.endswith(ending) for line in self.dispatches().splitlines())

    # ── the cases, in the shell test's order ────────────────────────────────────────────────

    def test_for_red_against_main_and_the_dispatchs_inputs(self) -> None:
        self.runs('{"databaseId": 3726, "number": 2517, "status": "completed"}',
                  '{"databaseId": 3700, "number": 2500, "status": "completed"}')
        self.jobs(3726, "takes-drift (germany):completed:failure@2", "takes-drift (united-kingdom):completed:success@1",
                  "leg (germany):completed:failure")
        self.jobs(900, "takes-drift (germany):completed:failure@2")
        self.write("state/status-900", "completed\n")
        self.artifact(3726, "de", 0, 1, 37)
        self.artifact(900, "de", 0, 1, 37)
        self.assertEqual(1, self.drift("red", "--for-red", "2517"), self.err)
        # the red's own seed GROUP, pinned: the row replays exactly the seeds it failed on
        self.assertTrue(self.dispatched("-f drift-only=true -f takes-countries=de -f drift-groups=de:2"), self.dispatches())
        self.assertIn("red seeds germany=37 (the red's own)", self.err)
        self.assertEqual("DRIFT RED: no better than run 2517: takes-drift (germany): 1 -> 1 open", self.last())
        self.assertIn("\ntakes-drift (germany) [seed 37]: failure -- 0 divergence(s) from a whole resolve and 1 flip(s)",
                      "\n" + self.out)
        self.assertIn("Cinema|Film", self.out)
        self.assertIn("\n    reproduce: IdentityDrift de --seed 37\n", self.out)
        self.assertEqual(1, len(self.git(self.origin, "for-each-ref", "refs/heads/measure").splitlines()))

        self.no_dispatches()
        self.jobs(900, "takes-drift (germany):completed:success@2")
        self.assertEqual((0, "DRIFT CLEAN"), (self.drift("green", "--for-red", "3726"), self.last()))
        self.unnamed_group_and_partial_fixes()
        self.against_main()
        self.github_nested_names_and_nothing_to_judge()
        self.countries_seeds_and_skipped_rows()
        self.the_lane()

    def unnamed_group_and_partial_fixes(self) -> None:
        # A RED ROW NAMING NO GROUP (a pinned or older run): its country replays every group
        self.no_dispatches()
        self.jobs(3726, "takes-drift (germany):completed:failure")
        self.artifact(3726, "de", 0, 1, 581)
        self.jobs(900, "takes-drift (germany):completed:failure")
        self.artifact(900, "de", 0, 1, 581)
        self.assertEqual(1, self.drift("unnamed", "--for-red", "3726"))
        self.assertTrue(self.dispatched("-f drift-only=true -f takes-countries=de"), self.dispatches())
        self.assertIn("takes-drift (germany)", self.last())
        # A PARTIAL FIX (5df3295bd): fewer in one row, more in none, is progress; one row worse refutes it
        self.jobs(3726, "takes-drift (germany):completed:failure@1", "takes-drift (united-kingdom):completed:failure@2")
        self.artifact(3726, "de", 0, 2)
        self.artifact(3726, "uk", 1, 3)
        self.jobs(900, "takes-drift (germany):completed:failure@1", "takes-drift (united-kingdom):completed:failure@2")
        self.artifact(900, "de", 0, 2)
        self.artifact(900, "uk", 0, 1)
        self.no_dispatches()
        self.assertEqual(0, self.drift("partialfix", "--for-red", "3726"))
        self.assertTrue(self.dispatched("-f takes-countries=de,uk -f drift-groups=de:1,uk:2"), self.dispatches())
        self.assertEqual("DRIFT PROGRESS: takes-drift (united-kingdom): 4 -> 1 open -- still red: takes-drift (germany) "
                         "takes-drift (united-kingdom)", self.last())
        self.artifact(900, "de", 1, 2)
        self.assertEqual(1, self.drift("worse", "--for-red", "3726"))
        shutil.rmtree(self.path("state/artifacts-3726"))
        self.no_dispatches()
        self.write("state/number-3726", "2517\n")
        self.assertEqual(2, self.drift("nobase", "--for-red", "3726"))
        self.assertNotIn("drift-seeds", self.dispatches())

    def against_main(self) -> None:
        self.jobs(3726, "takes-drift (germany):completed:failure@1", "takes-drift (united-kingdom):completed:success@2")
        self.artifact(3726, "de", 0, 2)
        self.jobs(900, "takes-drift (germany):completed:failure@1", "takes-drift (united-kingdom):completed:failure@2")
        self.artifact(900, "de", 0, 2)
        self.artifact(900, "uk", 0, 3)
        self.no_dispatches()
        self.assertEqual(1, self.drift("born", "--against", "main", "--countries", "de,uk"))
        self.assertTrue(self.dispatched("-f drift-groups=de:1,uk:2"), self.dispatches())
        self.assertEqual("DRIFT RED: worse than run 3726: takes-drift (united-kingdom): 0 -> 3 open", self.last())
        self.jobs(900, "takes-drift (germany):completed:failure@1", "takes-drift (united-kingdom):completed:success@2")
        self.assertEqual(0, self.drift("notworse", "--against", "main", "--countries", "de,uk"))
        self.assertEqual("DRIFT NOT WORSE than run 3726: takes-drift (germany): 2 -> 2 open", self.last())
        self.no_dispatches()
        self.drift("profiled", "--profile", "--seeds", "1,2", "--countries", "de,uk")
        self.assertTrue(self.dispatched("-f drift-seeds=1,2 -f profile=true"), self.dispatches())
        self.jobs(900, "takes-drift (germany):completed:failure@1")
        self.assertEqual(2, self.drift("short", "--against", "main", "--countries", "de,uk"))
        self.assertEqual(2, self.drift("both", "--for-red", "3726", "--against", "main"))

    def github_nested_names_and_nothing_to_judge(self) -> None:
        # run 41250027249's github.com jobs (`leg (germany) / takes-drift-1 (germany)`), row 1 named as today's one row
        with open(RECORDED_JOBS) as f:
            recorded = json.load(f)
        recorded["jobs"] = [dict(j, name=j["name"].replace("takes-drift-1 ", "takes-drift ")) for j in recorded["jobs"]
                            if "takes-drift-2 " not in j["name"]]
        self.write("state/jobs-41250027249.json", json.dumps(recorded))
        self.write("state/status-41250027249", "completed\n")
        self.write("state/number-41250027249", "2600\n")
        self.runs('{"databaseId": 41250027249, "number": 2600, "status": "completed"}')
        self.assertEqual(1, self.drift("ghrun", "--run", "41250027249"))
        self.assertEqual("DRIFT RED: takes-drift (germany)", self.last())
        self.no_dispatches()
        self.drift("ghred", "--for-red", "41250027249")
        self.assertIn("red drift rows: takes-drift (germany) -> countries de, seed groups every group", self.err)
        self.no_dispatches()
        self.jobs(3700, "convergence (poland):completed:failure", "takes-drift (poland):completed:success@1")
        self.assertEqual((0, "DRIFT CLEAN (nothing to judge)"), (self.drift("none", "--for-red", "2500"), self.last()))
        self.assertFalse(os.path.exists(self.path("state/dispatches")))

    def countries_seeds_and_skipped_rows(self) -> None:
        self.jobs(900, "takes-drift (poland):completed:success", "takes-drift (spain):completed:cancelled")
        self.assertEqual(2, self.drift("partial", "--countries", "pl,es", "--seeds", "1"))
        self.assertTrue(self.dispatched("-f takes-countries=pl,es -f drift-seeds=1,"), self.dispatches())
        self.assertIn("takes-drift (spain) (cancelled)", self.last())
        self.assertEqual(2, self.drift("badseeds", "--seeds", "x"))
        self.jobs(901, "takes-drift (poland):completed:skipped", "takes-drift (spain):completed:skipped")
        self.write("state/status-901", "completed\n")
        self.assertEqual((2, "NO VERDICT: run 901 has no takes-drift row that passed or failed"),
                         (self.drift("allskipped", "--run", "901"), self.last()))
        self.jobs(901, "takes-drift (poland):completed:success", "takes-drift (spain):completed:skipped")
        self.assertEqual((0, "DRIFT CLEAN"), (self.drift("someskipped", "--run", "901"), self.last()))

    def lane(self) -> str:
        return next((line.rsplit(" -f lane=", 1)[1] for line in self.dispatches().splitlines() if " -f lane=" in line), "")

    def the_lane(self) -> None:
        # THE LANE (scripts/ci/measure-lane.sh): passed only to a workflow that has the input
        self.write("repo/.github/workflows/identity-takes.yml",
                   "name: Identity takes\non:\n    workflow_dispatch:\n        inputs:\n            lane:\n")
        self.git(self.checkout, "commit", "-qam", "identity-takes: the lane input")
        self.git(self.checkout, "push", "-q", "origin", "main")
        older, self.tip = self.tip, self.git(self.checkout, "rev-parse", "HEAD")
        self.no_dispatches()
        self.drift("landing", "--seeds", "1,2", "--countries", "de,uk")
        self.assertEqual("landing", self.lane())
        self.runs('{"databaseId": 3726, "number": 2517, "status": "completed"}')
        self.jobs(3726, "takes-drift (germany):completed:failure@2")
        self.artifact(3726, "de", 0, 1, 37)
        self.jobs(900, "takes-drift (germany):completed:success@2")
        self.no_dispatches()
        self.drift("redfix", "--for-red", "3726")
        self.assertEqual("red-fix", self.lane())
        self.no_dispatches()
        self.drift("optional", "--lane", "measure", "--seeds", "1,2", "--countries", "de,uk")
        self.assertEqual("", self.lane())
        self.no_dispatches()
        self.tip = older
        self.drift("old", "--seeds", "1,2", "--countries", "de,uk")
        self.assertNotIn("-f lane=", self.dispatches())
        self.assertEqual(2, self.drift("badlane", "--lane", "urgent"))


class OpenFindingsTest(unittest.TestCase):
    """A row's open findings, read off its verdict line: the values served in between count as divergences and flips do."""

    def test_the_values_served_in_between_count_and_a_verdict_from_before_them_reads_alike(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        from identity_drift_ci_runs import open_findings
        files = Files.in_memory()
        for line, found in (("1 divergence(s) from a whole resolve, 2 value(s) served in between on the way to a settled "
                             "take, and 3 flip(s) on the way the change adds over its base, beyond the allow-lists; 4 "
                             "pre-existing (backlog) flip(s) not failed -- seed(s) 1", "6"),
                            ("1 divergence(s) from a whole resolve and 3 flip(s) on the way, beyond the allow-lists", "4")):
            files.write_text("/d/verdict.txt", line + "\n")
            self.assertEqual(found, open_findings(files, "/d/verdict.txt"))
        self.assertEqual("", open_findings(files, "/d/none.txt"))


class BaselineFilesTest(unittest.TestCase):
    """The baseline run's artifacts and the verdict's reads, through in-memory files: downloaded once, the seed read
    off the artifact, the baseline copied beside the run's own, an unread verdict file told apart."""

    def reads(self, files: Files) -> Any:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import identity_drift_ci_runs as runs

        class Offline(runs.Runs):
            def __init__(self) -> None:
                self.downloads: list[str] = []
                self.baselines = Files(files.disk, "/bases")

            def download(self, run: str, directory: str) -> bool:
                self.downloads.append(run)
                files.write_text(f"{directory}/identity-drift-de-takes-drift/seed", "7,9\nmore\n")
                return True

        return Offline()

    def test_a_baseline_is_downloaded_once_and_its_seed_read_off_the_artifact(self) -> None:
        files = Files.in_memory()
        reads = self.reads(files)
        self.assertEqual("/bases/base-5", reads.base("5"))
        self.assertEqual("/bases/base-5", reads.base("5"))
        self.assertEqual(["5"], reads.downloads)
        self.assertEqual("7,9", reads.artifact_seed("5", "de"))
        self.assertEqual("", reads.artifact_seed("5", "uk"))

    def test_collecting_copies_the_baseline_beside_the_run_and_clears_what_was_there(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import identity_drift_ci_verdict as verdict
        import identity_drift_ci_runs as runs
        files = Files.in_memory()
        files.write_text("/out/stale.txt", "left from before")
        reads = self.reads(files)
        reads.drift_jobs = lambda run: [runs.Row("takes-drift (de)", "completed", "failure")]  # no gh here
        judged = verdict.Verdict(reads, verdict.Request("9", "/out", [], ["5"], "main", "", "", 1), files)
        judged.collect()
        self.assertFalse(files.exists("/out/stale.txt"))
        self.assertEqual("7,9\nmore\n", files.read_text("/out/base-5/identity-drift-de-takes-drift/seed"))
        self.assertEqual("none", verdict.text(files, "/out/none.txt", "none"))
        self.assertEqual("7,9\nmore", verdict.text(files, "/out/base-5/identity-drift-de-takes-drift/seed", ""))


class RequestedRowsTest(unittest.TestCase):
    def rows(self):
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        from identity_drift_ci_runs import Row
        return [Row("takes-drift (a)", "completed", "success"), Row("takes-drift (b)", "completed", "skipped"),
                Row("takes-drift (c)", "completed", "failure"), Row("", "completed", "success")]

    def test_with_none_expected_every_named_row_but_a_skipped_one_is_judged(self) -> None:
        import identity_drift_ci_verdict as verdict
        self.assertEqual(["takes-drift (a)", "takes-drift (c)"], [r.name for r in verdict.requested_rows(self.rows(), [])])

    def test_expected_rows_are_judged_even_when_skipped_and_the_absent_ones_are_missing(self) -> None:
        import identity_drift_ci_verdict as verdict
        expected = ["takes-drift (b)", "takes-drift (z)"]
        self.assertEqual(["takes-drift (b)"], [r.name for r in verdict.requested_rows(self.rows(), expected)])
        self.assertEqual((["takes-drift (z)"], 3), verdict.missing_and_judged(self.rows(), expected))


if __name__ == "__main__":
    unittest.main()
