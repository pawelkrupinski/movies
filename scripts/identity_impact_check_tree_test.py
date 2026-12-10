#!/usr/bin/env python3
"""The pure decisions of identity_impact_check_tree.py: the identity set's sbt lines and the JUnit reports that failed."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "ci"))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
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


if __name__ == "__main__":
    unittest.main()
