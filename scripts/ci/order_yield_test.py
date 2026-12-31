#!/usr/bin/env python3
"""scripts/ci/order_yield.py: Order independence yields the movies-measure lane to a running Code reports run by the SAME rule
as the mutation pass (mutation_yield.should_yield), leaves no fortnight untested (a Code reports completion catches up a
yielded run only), and a forced hand dispatch never yields. Run: python3 scripts/ci/order_yield_test.py"""
from __future__ import annotations

import io
import os
import re
import sys
import unittest
from contextlib import redirect_stdout
from typing import Any, Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.dirname(HERE), os.path.join(os.path.dirname(HERE), "lib")]
import order_yield  # noqa: E402
from order_yield import Plan  # noqa: E402

YIELDED = [{"name": "yielded", "conclusion": "success"}, {"name": "scala (reverse)", "conclusion": "skipped"}]
TESTED = [{"name": "seed", "conclusion": "success"}, {"name": "scala (reverse)", "conclusion": "success"}]
OFF_WEEK = [{"name": "seed", "conclusion": "success"}, {"name": "scala (reverse)", "conclusion": "skipped"}]
DUE_DAY, OFF_DAY = "2027-01-11", "2027-01-04"


class DecideTest(unittest.TestCase):
    def test_a_due_scheduled_run_yields_while_code_reports_is_active_and_runs_otherwise(self) -> None:
        self.assertEqual(Plan(False, True), order_yield.decide("schedule", DUE_DAY, False, True, lambda: False))
        self.assertEqual(Plan(True, False), order_yield.decide("schedule", DUE_DAY, False, False, lambda: False))

    def test_an_off_week_neither_runs_nor_yields(self) -> None:
        self.assertEqual(Plan(False, False), order_yield.decide("repository_dispatch", OFF_DAY, False, True, lambda: False))

    def test_a_hand_dispatch_yields_unless_forced(self) -> None:
        self.assertEqual(Plan(False, True), order_yield.decide("workflow_dispatch", OFF_DAY, False, True, lambda: False))
        self.assertEqual(Plan(True, False), order_yield.decide("workflow_dispatch", OFF_DAY, True, True, lambda: False))

    def test_a_code_reports_completion_runs_only_a_pending_catch_up_and_may_yield_again(self) -> None:
        self.assertEqual(Plan(True, False), order_yield.decide("workflow_run", DUE_DAY, False, False, lambda: True))
        self.assertEqual(Plan(False, False), order_yield.decide("workflow_run", DUE_DAY, False, False, lambda: False))
        self.assertEqual(Plan(False, True), order_yield.decide("workflow_run", DUE_DAY, False, True, lambda: True))


class CatchUpTest(unittest.TestCase):
    def test_the_newest_run_that_yielded_or_tested_decides_and_an_off_week_is_passed_over(self) -> None:
        self.assertTrue(order_yield.catch_up_pending([OFF_WEEK, YIELDED, TESTED]))
        self.assertFalse(order_yield.catch_up_pending([OFF_WEEK, TESTED, YIELDED]))
        self.assertFalse(order_yield.catch_up_pending([OFF_WEEK]))
        self.assertFalse(order_yield.catch_up_pending([]))

    def test_a_running_leg_counts_as_testing(self) -> None:
        self.assertFalse(order_yield.catch_up_pending([[{"name": "scala (shuffled)", "conclusion": None}], YIELDED]))

    def test_the_jobs_are_read_only_as_far_as_the_decision_needs(self) -> None:
        read: List[int] = []
        def runs():  # type: ignore[no-untyped-def]
            for i, jobs in enumerate([YIELDED, TESTED]):
                read.append(i)
                yield jobs
        self.assertTrue(order_yield.catch_up_pending(runs()))
        self.assertEqual([0], read)


class WorkflowTest(unittest.TestCase):
    def test_the_workflow_plans_through_the_script_and_gates_its_measure_legs_on_it(self) -> None:
        with open(os.path.join(HERE, "..", "..", ".github", "workflows", "order-independence.yml"), encoding="utf-8") as f:
            text = f.read()
        self.assertIn("workflows: [Code reports]", text)
        self.assertIn('scripts/ci/order_yield.py "$EVENT" "$today" "$FORCE"', text)
        self.assertIn("    yielded:\n        needs: seed\n        if: needs.seed.outputs.yield == 'true'", text)
        blocks = re.split(r"\n(?=    [\w-]+:\n)", text.split("\njobs:\n")[1])
        measure = [b for b in blocks if "movies-measure" in b.split("steps:")[0]]
        self.assertEqual(["scala", "android"], [b.strip().splitlines()[0].rstrip(":") for b in measure])
        for block in measure:  # due is false in a yielding run, so no measure leg starts
            self.assertIn("if: needs.seed.outputs.due == 'true'", block)


if __name__ == "__main__":
    unittest.main()
