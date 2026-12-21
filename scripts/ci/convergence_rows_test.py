#!/usr/bin/env python3
"""convergence_rows.py: the pure readings behind its costs and plan commands.

    python3 scripts/ci/convergence_rows_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import convergence_rows as rows  # noqa: E402


class ConvergenceRowsPureTest(unittest.TestCase):
    def test_job_records_are_the_json_lines_of_gh_output(self) -> None:
        self.assertEqual([{"a": 1}, {"b": 2}], rows.job_records('{"a": 1}\n\n{"b": 2}\n'))
        self.assertEqual([], rows.job_records(""))

    def test_a_plan_report_names_each_suite_and_the_runners_all_take(self) -> None:
        plans = {"suite": {"row": {"max-parallel": 3, "minutes": 5, "phases": ["a"]}}}
        report = rows.plan_report(plans)
        self.assertEqual("suite:", report.splitlines()[0])
        self.assertTrue(report.splitlines()[-1].startswith("3 of "))


if __name__ == "__main__":
    unittest.main()
