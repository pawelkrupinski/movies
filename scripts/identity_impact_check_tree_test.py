#!/usr/bin/env python3
"""The pure decisions of identity_impact_check_tree.py: the identity set's sbt lines and the JUnit reports that failed."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_impact_check  # noqa: E402,F401  (puts scripts/ci and scripts/lib on the path)
import identity_impact_check_tree as tree  # noqa: E402

PASSING = b'<?xml version="1.0" encoding="UTF-8"?><testsuite name="a.Passing" failures="0" errors="0"/>'
FAILING = b'<?xml version="1.0" encoding="UTF-8"?><testsuite name="a.Failing" failures="1" errors="0"/>'
ERRORING = b'<testsuite name="a.Erroring" errors="2"/>'


class TreeValuesTest(unittest.TestCase):
    def test_only_the_identity_rows_of_local_tests_name_the_set(self) -> None:
        lines = ["# comment", "identity sbt worker/testOnly A", "unit sbt testUnit", "identity   sbt   it/test", "identity"]
        self.assertEqual(["worker/testOnly A", "it/test"], tree.set_lines_in(lines))

    def test_a_report_with_failures_or_errors_names_its_class(self) -> None:
        self.assertEqual("a.Failing", tree.failed_class(FAILING))
        self.assertEqual("a.Erroring", tree.failed_class(ERRORING))

    def test_a_passing_or_unparsable_report_names_none(self) -> None:
        self.assertIsNone(tree.failed_class(PASSING))
        self.assertIsNone(tree.failed_class(b"<testsuite"))

    def test_a_failing_report_without_a_name_is_the_empty_class(self) -> None:
        self.assertEqual("", tree.failed_class(b'<testsuite failures="1"/>'))

    def test_a_failed_run_with_no_failing_report_says_so(self) -> None:
        self.assertEqual({"(the run failed with no failing report: a.log)"}, tree.with_unexplained(1, set(), "a.log"))

    def test_a_run_that_passed_or_names_its_failures_adds_nothing(self) -> None:
        self.assertEqual(set(), tree.with_unexplained(0, set(), "a.log"))
        self.assertEqual({"a.Failing"}, tree.with_unexplained(1, {"a.Failing"}, "a.log"))

    def test_a_step_that_was_not_done_raises_its_failure(self) -> None:
        tree.required(True, "unused")
        with self.assertRaisesRegex(RuntimeError, "no impact"):
            tree.required(False, "no impact")

    def test_a_selection_of_all_runs_every_class_of_the_area_else_the_chosen_ones(self) -> None:
        area = {"worker": {"a.A", "a.B"}}
        chosen = {"worker": {"a.A", "c.C"}}
        every = tree.Selection(["x"], chosen, area, [])
        some = tree.Selection([], chosen, area, [])
        self.assertEqual(area, every.selected_of(area))
        self.assertEqual({"worker": {"a.A"}}, some.selected_of(area))


if __name__ == "__main__":
    unittest.main()
