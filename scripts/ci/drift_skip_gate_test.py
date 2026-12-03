#!/usr/bin/env python3
"""scripts/ci/drift_skip_gate.py: the decision over values (pure), the previous run it skips from, the statuses it
posts and settles, and the preflight over an in-memory repository and a fake forge. Every RUN case here is what one
mutant of drift_skip_gate_mutation_test.py lets through. DRIFT_SKIP_GATE_UNDER_TEST names another copy of the gate to
test (the mutation test's mutants). Run: python3 scripts/ci/drift_skip_gate_test.py"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import sys
import unittest
from typing import Any, Callable, Dict, List, Optional, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import tool_git  # noqa: E402
import pathlib  # noqa: E402

HERE_ROOT = pathlib.Path(HERE).parent.parent

_spec = importlib.util.spec_from_file_location(
    "drift_skip_gate_under_test", os.environ.get("DRIFT_SKIP_GATE_UNDER_TEST") or os.path.join(HERE, "drift_skip_gate.py"))
assert _spec and _spec.loader
gate: Any = importlib.util.module_from_spec(_spec)
# registered before it runs: Python <= 3.12's dataclasses look the module up in sys.modules for its annotations
sys.modules[_spec.name] = gate
_spec.loader.exec_module(gate)

SINCE, HEAD = "a" * 40, "b" * 40
PAIRS = '{"pl":"run 1"}'
HARNESS = ["worker/src/test/scala/scripts/IdentityDrift.scala", "scripts/ci/identity_drift_check.py"]


def every(_: str) -> "set[str]":
    return set(gate.CODES)


def decide(changed: Optional[List[str]], mode: str = "shadow", since: str = SINCE, head: str = HEAD, pairs: str = PAIRS,
           since_pairs: Optional[str] = None, reach: Any = every) -> Any:
    return gate.decide(mode, since, head, pairs, gate.pairs_hash(pairs) if since_pairs is None else since_pairs, changed,
                       HARNESS, reach)


class DecideTest(unittest.TestCase):
    def test_a_range_of_docs_web_and_workflows_skips_every_country(self) -> None:
        d = decide(["docs/x.md", "web/src/main/assets/js/a.js", ".github/workflows/main.yml", "scripts/agent-procs"])
        self.assertEqual(gate.CODES, d.would, d.why)

    def test_a_replay_input_reaches_what_the_footprint_says(self) -> None:
        d = decide(["worker/src/main/scala/services/cinemas/de/X.scala"], reach=lambda p: {"de"})
        self.assertEqual(["pl", "uk", "us", "es"], d.would)
        self.assertIn("reach de", d.why)

    def test_other_modules_specs_and_it_configs_are_never_built_by_the_replay(self) -> None:
        d = decide(["identity/src/test/scala/A.scala", "worker/src/it/scala/B.scala", "itkit/src/main/scala/C.scala"])
        self.assertEqual(gate.CODES, d.would, d.why)

    def test_the_workers_own_specs_are_built_by_the_replay(self) -> None:
        self.assertEqual([], decide(["worker/src/test/scala/services/X.scala"]).would)

    def test_a_replay_input_the_footprint_says_reaches_no_country_reaches_every_one(self) -> None:
        # identity_impact leaves http/ out (the identity specs never build it); the worker's replay does
        d = decide(["http/src/main/scala/tools/Charset.scala"], reach=lambda p: set())
        self.assertEqual([], d.would, d.why)

    def test_a_path_the_footprint_reaches_everywhere_runs_every_country(self) -> None:
        self.assertEqual([], decide(["common/src/main/scala/models/Film.scala"]).would)

    def test_the_mode_must_be_shadow_or_enforce(self) -> None:
        for mode in ("off", "", "enforced"):
            with self.subTest(mode=mode):
                self.assertEqual([], decide(["docs/x.md"], mode=mode).would)

    def test_no_previous_run_runs_every_country(self) -> None:
        self.assertEqual([], decide(["docs/x.md"], since="").would)

    def test_abbreviated_commit_names_run_every_country(self) -> None:
        self.assertEqual([], decide(["docs/x.md"], since="abc1234").would)

    def test_the_same_commit_again_runs_every_country(self) -> None:
        self.assertEqual([], decide([], since=HEAD).would)

    def test_unpinned_pairs_run_every_country(self) -> None:
        self.assertEqual([], decide(["docs/x.md"], pairs="{}", since_pairs="").would)

    def test_pairs_moved_since_run_every_country(self) -> None:
        d = decide(["docs/x.md"], since_pairs="0123456789ab")
        self.assertEqual([], d.would)
        self.assertIn("pinned pairs changed", d.why)

    def test_a_range_git_could_not_diff_runs_every_country(self) -> None:
        self.assertEqual([], decide(None).would)

    def test_a_change_to_the_drift_tooling_runs_every_country(self) -> None:
        for path in ("scripts/ci/identity_drift_check.py", "test/resources/fixtures/drift-gate-seeds.tsv",
                     ".github/workflows/identity-takes.yml", "scripts/ci/drift_skip_gate.py"):
            with self.subTest(path=path):
                d = decide(["docs/x.md", path])
                self.assertEqual([], d.would)
                self.assertIn("tooling", d.why)

    def test_every_file_the_convergence_workflows_run_is_drift_tooling(self) -> None:
        text = (HERE_ROOT / ".github/convergence-paths.txt").read_text(encoding="utf-8")
        tooling = gate.run_by_workflows(text)
        self.assertIn(".github/scripts/convergence-setup.sh", tooling)
        d = gate.decide("shadow", SINCE, HEAD, PAIRS, gate.pairs_hash(PAIRS),
                        ["docs/x.md", ".github/scripts/convergence-setup.sh"], HARNESS + tooling, every)
        self.assertEqual([], d.would)
        self.assertIn("tooling", d.why)

    def test_a_footprint_that_fails_runs_every_country(self) -> None:
        def broken(_: str) -> "set[str]":
            raise RuntimeError("git show failed")
        d = decide(["common/src/main/resources/title-rules.tsv"], reach=broken)
        self.assertEqual([], d.would)
        self.assertIn("footprint failed", d.why)


class SinceTest(unittest.TestCase):
    RUNS = [{"databaseId": 7, "headSha": "c" * 40, "status": "completed", "conclusion": "success"},
            {"databaseId": 8, "headSha": SINCE, "status": "completed", "conclusion": "success"},
            {"databaseId": 9, "headSha": "d" * 40, "status": "completed", "conclusion": "cancelled"},
            {"databaseId": 11, "headSha": "e" * 40, "status": "queued", "conclusion": ""}]

    @staticmethod
    def answered(*ids: int) -> Callable[[Dict[str, Any]], str]:
        """The pairs each run's own `drift skip gate` status records: only the runs `ids` posted one."""
        return lambda run: "p" if int(run["databaseId"]) in ids else ""

    def test_the_newest_earlier_run_the_gate_answered_for_and_passed(self) -> None:
        found, pairs = gate.since_of(10, self.RUNS, self.answered(7, 8))
        self.assertEqual((SINCE, "p"), (found["headSha"] if found else "", pairs))

    def test_a_red_previous_run_leaves_nothing_to_skip_from(self) -> None:
        runs = self.RUNS + [{"databaseId": 9, "headSha": "f" * 40, "status": "completed", "conclusion": "failure"}]
        self.assertEqual((None, ""), gate.since_of(10, runs, self.answered(7, 8, 9)))

    def test_a_run_that_answered_nothing_is_walked_past_to_the_one_that_did(self) -> None:
        """The drift debounce's run (every drift row left out, no status of its own), red or green: the range starts
        at the run before it that the gate answered for, and covers its commits too."""
        runs = self.RUNS + [{"databaseId": 9, "headSha": "f" * 40, "status": "completed", "conclusion": "failure"}]
        found, _pairs = gate.since_of(10, runs, self.answered(7, 8))
        self.assertEqual(SINCE, found["headSha"] if found else "")

    def test_a_previous_run_still_running_leaves_nothing_to_skip_from(self) -> None:
        self.assertEqual((None, ""), gate.since_of(12, self.RUNS, self.answered(7, 8)))

    def test_no_earlier_run_the_gate_answered_for(self) -> None:
        self.assertEqual((None, ""), gate.since_of(7, self.RUNS, self.answered(7, 8)))
        self.assertEqual((None, ""), gate.since_of(10, self.RUNS, self.answered()))


class PairsOfStatusTest(unittest.TestCase):
    def test_the_pairs_the_previous_run_posted(self) -> None:
        self.assertEqual("0123456789ab", gate.pairs_of_status("pairs 0123456789ab; run 8; shadow; why", 8))

    def test_a_status_another_run_posted_says_nothing_of_this_one(self) -> None:
        # a takes-only run on the commit after the full run that posted: never main's suite
        self.assertEqual("", gate.pairs_of_status("pairs 0123456789ab; run 7; shadow; why", 8))


class JudgedTest(unittest.TestCase):
    def test_a_shadow_skip_whose_rows_passed_agrees(self) -> None:
        self.assertEqual(("success", "shadow: gate SKIP, rows passed -- agree"),
                         gate.judged("shadow", "de", ["de"], {"takes-drift (germany)": "success"}))

    def test_a_shadow_skip_whose_row_failed_disagrees(self) -> None:
        state, said = gate.judged("shadow", "de", ["de"], {"takes-drift (germany)": "failure"})
        self.assertEqual("failure", state)
        self.assertIn("DISAGREE", said)

    def test_rows_that_did_not_decide_are_no_skip_counted(self) -> None:
        _, said = gate.judged("shadow", "de", ["de"], {"takes-drift (germany)": "cancelled"})
        self.assertNotIn("gate SKIP", said)

    def test_a_country_run_is_said_so(self) -> None:
        self.assertEqual(("success", "shadow: gate RUN"), gate.judged("shadow", "pl", ["de"], {}))

    def test_rows_are_read_by_their_inner_name(self) -> None:
        jobs = [{"name": "leg (germany) / takes-drift (germany)", "conclusion": "failure"},
                {"name": "leg (germany) / takes (germany)", "conclusion": "success"},
                {"name": "leg (germany) / takes-drift-2 (germany)", "conclusion": "success"}]  # retired 2026-12-03
        self.assertEqual({"germany": {"takes-drift (germany)": "failure"}}, gate.country_rows(jobs))


class FakeForge:
    def __init__(self, runs: Optional[List[Dict[str, Any]]], since_status: str = "",
                 jobs: Optional[List[Dict[str, Any]]] = None) -> None:
        self.sha, self.posted = HEAD, []  # type: Tuple[str, List[Tuple[str, str, str]]]
        self._runs, self._status, self._jobs = runs, since_status, jobs

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        return self._runs

    def status(self, sha: str, context: str) -> str:
        return self._status

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        return self._jobs

    def post(self, context: str, state: str, description: str) -> bool:
        self.posted.append((context, state, description))
        return True


def outputs(text: str) -> Dict[str, str]:
    return dict(line.split("=", 1) for line in text.splitlines() if "=" in line)


class PreflightTest(unittest.TestCase):
    def setUp(self) -> None:
        self.repo = tool_git.InMemoryGitRepo()
        self.since = self.repo.commit({"identity/src/main/scala/A.scala": "a", "docs/x.md": "x"}, "base")
        self.head = self.repo.commit({"docs/x.md": "y"}, "docs only")

    def preflight(self, mode: str, forge: FakeForge) -> Dict[str, str]:
        forge.sha = self.head
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            gate.cmd_preflight({"mode": mode, "pairs": PAIRS}, forge, self.repo, 20, HARNESS)
        return outputs(out.getvalue())

    def forge(self, conclusion: str = "success") -> FakeForge:
        return FakeForge([{"databaseId": 19, "headSha": self.since, "status": "completed", "conclusion": conclusion}],
                         f"pairs {gate.pairs_hash(PAIRS)}; run 19; shadow; ...")

    def test_shadow_answers_skip_but_leaves_nothing_out_and_posts_each_answer_pending(self) -> None:
        forge = self.forge()
        said = self.preflight("shadow", forge)
        self.assertEqual("", said["drift-skip"])
        self.assertEqual(",".join(gate.CODES), said["drift-skip-would"])
        self.assertEqual("shadow", said["drift-skip-mode"])
        self.assertEqual(("drift skip gate", "success"), forge.posted[0][:2])
        self.assertTrue(forge.posted[0][2].startswith(f"pairs {gate.pairs_hash(PAIRS)}; run 20; shadow;"))
        self.assertEqual([("drift skip gate (poland)", "pending", "shadow: would SKIP, awaiting the rows")],
                         [p for p in forge.posted if p[0].endswith("(poland)")])

    def test_enforce_leaves_the_skipped_countries_out(self) -> None:
        said = self.preflight("enforce", self.forge())
        self.assertEqual(",".join(gate.CODES), said["drift-skip"])

    def test_a_red_previous_run_leaves_nothing_out(self) -> None:
        said = self.preflight("enforce", self.forge("failure"))
        self.assertEqual("", said["drift-skip"])
        self.assertEqual("", said["drift-skip-would"])

    def test_a_previous_run_that_was_no_full_suite_leaves_nothing_out(self) -> None:
        forge = self.forge()
        forge._runs = [dict(forge._runs[0], databaseId=18)]  # the status names run 19, a full run of another commit
        self.assertEqual("", self.preflight("enforce", forge)["drift-skip-would"])

    def test_a_debounced_run_between_is_walked_past(self) -> None:
        forge = self.forge()
        forge._runs = [dict(forge._runs[0]), {"databaseId": 18, "headSha": "f" * 40, "status": "completed",
                                               "conclusion": "success"}]
        forge._runs[0]["databaseId"] = 17
        forge._status = f"pairs {gate.pairs_hash(PAIRS)}; run 17; shadow; ..."
        self.assertEqual(",".join(gate.CODES), self.preflight("enforce", forge)["drift-skip"])

    def test_an_unreadable_run_list_leaves_nothing_out(self) -> None:
        self.assertEqual("", self.preflight("enforce", FakeForge(None))["drift-skip"])

    def test_judge_settles_each_skip_against_the_rows(self) -> None:
        forge = FakeForge([], jobs=[{"name": "leg (germany) / takes-drift (germany)", "conclusion": "failure"},
                                    {"name": "leg (poland) / takes-drift (poland)", "conclusion": "success"}])
        with contextlib.redirect_stdout(io.StringIO()):
            gate.cmd_judge({"mode": "shadow", "would": "pl,de", "run": "5"}, forge)
        self.assertEqual([("drift skip gate (poland)", "success", "shadow: gate SKIP, rows passed -- agree"),
                          ("drift skip gate (germany)", "failure", "shadow: gate SKIP, rows failed -- DISAGREE")],
                         forge.posted)


if __name__ == "__main__":
    unittest.main()
