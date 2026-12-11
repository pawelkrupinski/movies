#!/usr/bin/env python3
"""order_compare_readers.failed_junit / failed_classes: the classes of failing JUnit test cases, found under any depth."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import order_compare_readers as readers  # noqa: E402

XML = ('<testsuite><testcase classname="a.A" name="ok"/><testcase classname="b.B" name="bad"><failure/></testcase>'
       '\n<testcase classname="c.C" name="err"><error/></testcase></testsuite>')


class FailedJunitTest(unittest.TestCase):
    def test_failure_and_error_cases_name_their_classes(self) -> None:
        self.assertEqual(["b.B", "c.C"], readers.failed_classes(XML))

    def test_reports_are_found_under_nested_directories_and_a_missing_one_names_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            nested = os.path.join(root, "debug", "deep")
            os.makedirs(nested)
            with open(os.path.join(nested, "TEST-a.xml"), "w") as f:
                f.write(XML)
            with open(os.path.join(root, "notes.txt"), "w") as f:
                f.write(XML)
            self.assertEqual(["b.B", "c.C"], readers.failed_junit(root))
            self.assertEqual([], readers.failed_junit(os.path.join(root, "absent")))



class FailedSuitesInTest(unittest.TestCase):
    def test_suites_under_each_heading_stop_at_the_first_other_line(self) -> None:
        log = "[info] x\n[error] Failed tests:\n[error] \ta.A\n[error] \tb.B\n[info] done\n[error] \tc.C\n"
        self.assertEqual(["a.A", "b.B"], readers.failed_suites_in(log))


if __name__ == "__main__":
    unittest.main()
