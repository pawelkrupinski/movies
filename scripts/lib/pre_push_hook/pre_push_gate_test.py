"""What the pre-push gate says of a verdict it could not read or a red episode (pre_push_gate): words over values, no gh.
Run: python3 scripts/lib/pre_push_hook/pre_push_gate_test.py"""
from __future__ import annotations

import os
import shutil
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from typing import List, Optional, Sequence, Tuple  # noqa: E402

from pre_push_hook.pre_push_gate import (Gate, Reading, Said, Verdict, WorkflowAsked, episode_note, may_pass_over,  # noqa: E402
                                         unread_warning, workflow_read)
from pre_push_hook.plan.pre_push_repo import Recorded, Repo  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

RED = Verdict("failure", "9", "http://run/9", ["9/12", "7/10"])


class UnreadWarningTest(unittest.TestCase):
    def test_a_cut_off_gh_says_so_with_its_bound(self) -> None:
        self.assertEqual("gh did not answer Main's verdict within 15s (3 attempts): cut off",
                         unread_warning("Main", 124, "", 15, 3))

    def test_a_failed_gh_gives_its_first_error_line(self) -> None:
        self.assertEqual("could not read Main's verdict from gh (HTTP 502) in 3 attempts",
                         unread_warning("Main", 1, "HTTP 502\nretry later\n", 15, 3))


class EpisodeNoteTest(unittest.TestCase):
    def test_a_one_run_episode_says_nothing(self) -> None:
        self.assertEqual("", episode_note([]))
        self.assertEqual("", episode_note(["owner/repo/runs/9"]))

    def test_a_longer_episode_lists_its_runs_by_number(self) -> None:
        self.assertEqual("...its red episode since the last green: #7 #9 12 (a Fixes-Red: naming one failing the same way counts)",
                         episode_note(["owner/repo/runs/7", "x/9", "12"]))


class WorkflowReadTest(unittest.TestCase):
    def read(self, code: int = 0, verdict: Optional[Verdict] = None, only: Optional[str] = None):
        return workflow_read(1, WorkflowAsked(code, "HTTP 502\n", verdict, only), 15, 3)

    def test_an_unread_verdict_is_unread_with_gh_s_reason(self) -> None:
        read = self.read(code=1)
        self.assertEqual((" 1:unread", "Identity model convergence's verdict unread", None), read[:3])
        self.assertEqual([Said(True, "could not read Identity model convergence's verdict from gh (HTTP 502) in 3 attempts")], read.said)

    def test_no_run_and_a_green_run_say_nothing(self) -> None:
        self.assertEqual((" 1:none", "", None, []), tuple(self.read()))
        self.assertEqual((" 1:success:5", "", None, []), tuple(self.read(verdict=Verdict("success", "5", "u", []))))

    def test_a_red_run_of_unproven_checks_reports_without_gating(self) -> None:
        read = self.read(verdict=RED, only="a, b")
        self.assertEqual((" 1:failure:9:report-only", "", None), read[:3])
        self.assertIn("REPORTS, it does not gate (a, b; .github/gating-checks.tsv)", read.said[0].text)

    def test_a_red_run_gates_and_its_episode_is_noted_below_the_warning(self) -> None:
        read = self.read(verdict=RED)
        self.assertEqual((" 1:failure:9", "", RED), read[:3])
        self.assertEqual([True, False], [said.warning for said in read.said])
        reading = Reading()
        reading.absorb(1, read)
        self.assertEqual((" 1:failure:9", ["9"], {1: ["9/12", "7/10"]}), (reading.state, reading.reds, reading.episodes))

    def test_only_a_red_run_is_looked_at_again_and_at_most_three_times(self) -> None:
        self.assertIs(RED, may_pass_over(RED, 2))
        self.assertIsNone(may_pass_over(RED, 3))
        self.assertIsNone(may_pass_over(None, 0))
        self.assertIsNone(may_pass_over(Verdict("success", "5", "u", []), 0))


class AnsweringGh:
    """gh as a script: `gh run view` answers each run's failed jobs, `gh run list` the next verdicts."""
    seconds = 15

    def __init__(self, failed: dict, listed: List[str]) -> None:
        self.failed, self.listed = failed, list(listed)

    def ask(self, argv: Sequence[str]) -> Tuple[int, str, str]:
        if argv[:3] == ["gh", "run", "view"]:
            return 0, "".join(job + "\n" for job in self.failed[argv[3]]), ""
        return 0, self.listed.pop(0), ""


class CompleteTest(unittest.TestCase):
    """AN INCOMPLETE RUN IS NO VERDICT: a red run failing in aggregates alone is passed over, at most three times."""

    def gate(self, failed: dict, listed: List[str]) -> Tuple[Gate, Recorded]:
        say = Recorded()
        root = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, root)
        os.makedirs(f"{root}/.github")
        with open(f"{root}/.github/gating-checks.tsv", "w") as registry:
            registry.write("job\tidentity-model-convergence.yml\tverdict complete\taggregate\n")
        return Gate(Repo(root, {}, Files(LocalDisk(), root)), say, AnsweringGh(failed, listed)), say

    def test_a_run_with_a_failed_job_of_its_own_stays_red(self) -> None:
        gate, say = self.gate({"9": ["build"]}, [])
        self.assertIs(RED, gate.complete(1, RED))
        self.assertEqual([], say.lines)

    def test_a_run_gh_cannot_say_the_jobs_of_stays_red(self) -> None:
        gate, _ = self.gate({"9": []}, [])
        self.assertIs(RED, gate.complete(1, RED))

    def test_a_run_failing_in_aggregates_alone_is_passed_over_for_the_complete_run_before_it(self) -> None:
        gate, say = self.gate({"9": ["verdict complete"]}, ["success 7 http://run/7 "])
        self.assertEqual(Verdict("success", "7", "http://run/7", []), gate.complete(1, RED))
        self.assertEqual([("log", "Identity model convergence's run 9 is NO VERDICT: only an aggregate failed (an "
                                  "incomplete run); the complete run before it decides", True)], say.lines)

    def test_three_runs_are_passed_over_and_the_fourth_stays(self) -> None:
        runs = {str(n): ["verdict complete"] for n in (9, 8, 7, 6)}
        gate, say = self.gate(runs, [f"failure {n} http://run/{n} " for n in (8, 7, 6)])
        self.assertEqual("6", gate.complete(1, RED).run)
        self.assertEqual(3, len(say.lines))

    def test_a_success_and_no_run_are_returned_as_they_are(self) -> None:
        gate, _ = self.gate({}, [])
        green = Verdict("success", "5", "u", [])
        self.assertIs(green, gate.complete(0, green))
        self.assertIsNone(gate.complete(0, None))


if __name__ == "__main__":
    unittest.main()
