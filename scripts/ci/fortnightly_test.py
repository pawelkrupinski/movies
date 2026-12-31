#!/usr/bin/env python3
"""scripts/ci/fortnightly.py: a scheduled run is due every other week counted from its anchor Monday, across a 53-week ISO
year too; a hand dispatch always is; a date that is not one is refused, never a guess. Run: python3 scripts/ci/fortnightly_test.py"""
from __future__ import annotations

import io
import os
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from typing import List, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fortnightly  # noqa: E402


def run(argv: List[str]) -> Tuple[int, str, str]:
    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        status = fortnightly.main(argv)
    return status, out.getvalue(), err.getvalue()


class FortnightlyTest(unittest.TestCase):
    def test_a_scheduled_run_is_due_on_the_anchor_week_and_every_second_week_after(self) -> None:
        self.assertEqual(["true", "false", "true", "false"],
                         [fortnightly.due("schedule", d) for d in ("2026-12-28", "2027-01-04", "2027-01-11", "2027-01-18")])

    def test_the_external_schedulers_dispatch_is_the_schedule(self) -> None:
        self.assertEqual(("true", "false"), (fortnightly.due("repository_dispatch", "2027-01-11"),
                                             fortnightly.due("repository_dispatch", "2027-01-04")))

    def test_a_run_late_into_its_week_keeps_its_weeks_answer(self) -> None:
        self.assertEqual(("true", "false"), (fortnightly.due("schedule", "2027-01-17"), fortnightly.due("schedule", "2027-01-05")))

    def test_iso_week_53_and_week_1_are_not_both_due(self) -> None:
        # 2026 has an ISO week 53 (Monday 12-28) and week 1 of 2027 follows it: an odd/even ISO week rule runs both or neither.
        self.assertNotEqual(fortnightly.due("schedule", "2026-12-28"), fortnightly.due("schedule", "2027-01-04"))

    def test_a_hand_dispatch_is_always_due(self) -> None:
        self.assertEqual("true", fortnightly.due("workflow_dispatch", "2027-01-04"))

    def test_the_cli_prints_the_answer(self) -> None:
        self.assertEqual((0, "false\n"), run(["schedule", "2027-01-04"])[:2])

    def test_a_date_that_is_not_one_is_refused(self) -> None:
        status, out, err = run(["schedule", "2027-13-01"])
        self.assertEqual((2, ""), (status, out))
        self.assertIn("not a YYYY-MM-DD date", err)

    def test_a_missing_argument_is_refused(self) -> None:
        self.assertEqual(2, run(["schedule"])[0])


if __name__ == "__main__":
    unittest.main()
