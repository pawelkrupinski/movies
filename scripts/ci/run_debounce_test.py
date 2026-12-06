#!/usr/bin/env python3
"""scripts/ci/run_debounce.py, THE DEBOUNCE RULE: when main's run leaves its measured rows out (defer) and when a tail
dispatches a run that covers them (due); which jobs count (coverage). run_debounce_mutation_test.py runs these against
each of its mutants (`module`). Run: python3 scripts/ci/run_debounce_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from datetime import datetime, timezone
from typing import Any, Dict

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE]
import run_debounce  # noqa: E402

module = run_debounce  # the module under test: the mutation test swaps in each mutant
NOW = datetime(2026, 12, 3, 12, 0, tzinfo=timezone.utc).timestamp()
RULE = run_debounce.Rule(minutes=30.0, run="measured", ran="ran the rows", left_out="left the rows out")
RAN, LEFT_OUT, UNREAD = run_debounce.Coverage.RAN, run_debounce.Coverage.LEFT_OUT, run_debounce.Coverage.UNREAD


def run(run_id: int, minutes_ago: float, conclusion: str = "success", status: str = "completed") -> Dict[str, Any]:
    ended = datetime.fromtimestamp(NOW - minutes_ago * 60, tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    return {"databaseId": run_id, "headSha": f"{run_id:040d}", "status": status, "conclusion": conclusion, "updatedAt": ended}


def replayed(*ids: int) -> run_debounce.Ran:
    """The runs `ids` ran the measured rows; every other left them out."""
    return lambda r: RAN if int(r["databaseId"]) in ids else LEFT_OUT


class CoverageTest(unittest.TestCase):
    def measured(self, name: str) -> bool:
        return name.startswith("convergence (")

    def test_a_measured_job_run_to_a_verdict_is_ran(self) -> None:
        for conclusion in ("success", "failure", "timed_out"):
            jobs = [{"name": "leg (poland) / convergence (poland)", "conclusion": conclusion}]
            self.assertIs(RAN, module.coverage(jobs, self.measured), conclusion)

    def test_other_jobs_or_a_skipped_or_cancelled_measured_job_are_left_out(self) -> None:
        jobs = [{"name": "preflight", "conclusion": "success"},
                {"name": "leg (poland) / convergence (poland)", "conclusion": "skipped"},
                {"name": "leg (spain) / convergence (spain)", "conclusion": "cancelled"}]
        self.assertIs(LEFT_OUT, module.coverage(jobs, self.measured))
        self.assertIs(LEFT_OUT, module.coverage([], self.measured))

    def test_the_inner_name_is_matched_not_the_caller(self) -> None:
        self.assertIs(LEFT_OUT, module.coverage([{"name": "convergence (x) / other", "conclusion": "success"}], self.measured))

    def test_an_unread_job_list_is_unread(self) -> None:
        self.assertIs(UNREAD, module.coverage(None, self.measured))


class DeferTest(unittest.TestCase):
    def test_a_green_measured_run_under_30_minutes_ago_defers(self) -> None:
        answer = module.defer(RULE, NOW, 20, [run(19, 10), run(18, 40)], replayed(18, 19))
        self.assertTrue(answer.yes, answer.why)

    def test_the_measured_run_is_found_past_runs_that_left_the_rows_out(self) -> None:
        self.assertTrue(module.defer(RULE, NOW, 20, [run(19, 2), run(18, 20)], replayed(18)).yes)
        self.assertFalse(module.defer(RULE, NOW, 20, [run(19, 2), run(18, 31)], replayed(18)).yes)

    def test_a_measured_run_30_minutes_ago_or_more_runs(self) -> None:
        answer = module.defer(RULE, NOW, 20, [run(19, 30)], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("ended 30 min ago", answer.why)

    def test_a_red_measured_run_is_never_debounced(self) -> None:
        answer = module.defer(RULE, NOW, 20, [run(19, 1, "failure")], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("red", answer.why)

    def test_cancelled_running_and_later_runs_are_no_measured_run(self) -> None:
        runs = [run(21, 1), run(19, 1, "cancelled"), run(18, 1, "", "in_progress"), run(17, 50)]
        self.assertFalse(module.defer(RULE, NOW, 20, runs, replayed(17, 18, 19, 21)).yes)

    def test_no_measured_run_within_the_walk_runs(self) -> None:
        runs = [run(i, 1) for i in range(1, 20)]
        answer = module.defer(RULE, NOW, 20, runs, replayed(1))  # 18 runs back: past WALK
        self.assertFalse(answer.yes)
        self.assertIn("no measured run", answer.why)

    def test_unreadable_runs_or_jobs_run(self) -> None:
        self.assertFalse(module.defer(RULE, NOW, 20, None, replayed(19)).yes)
        self.assertFalse(module.defer(RULE, NOW, 20, [run(19, 1)], lambda r: UNREAD).yes)


class DueTest(unittest.TestCase):
    def test_a_left_out_newest_run_is_covered_once_the_measured_run_is_30_minutes_old(self) -> None:
        self.assertTrue(module.due(RULE, NOW, [run(20, 5), run(19, 35)], replayed(19)).yes)
        answer = module.due(RULE, NOW, [run(20, 5), run(19, 25)], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("not yet", answer.why)

    def test_a_newest_run_that_ran_the_rows_is_covered(self) -> None:
        self.assertFalse(module.due(RULE, NOW, [run(20, 50)], replayed(20)).yes)

    def test_a_queued_or_running_run_covers_main(self) -> None:
        self.assertFalse(module.due(RULE, NOW, [run(21, 0, "", "queued"), run(20, 50), run(19, 90)], replayed(19)).yes)

    def test_a_red_newest_run_waits_for_its_fix(self) -> None:
        self.assertFalse(module.due(RULE, NOW, [run(20, 50, "failure"), run(19, 90)], replayed(19)).yes)

    def test_no_measured_run_in_reach_dispatches_but_an_unread_one_waits(self) -> None:
        self.assertTrue(module.due(RULE, NOW, [run(20, 5)], replayed()).yes)
        self.assertFalse(module.due(RULE, NOW, [run(20, 5)], lambda r: UNREAD).yes)
        self.assertFalse(module.due(RULE, NOW, None, replayed()).yes)
        self.assertFalse(module.due(RULE, NOW, [], replayed()).yes)


if __name__ == "__main__":
    unittest.main()
