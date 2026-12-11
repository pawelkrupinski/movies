#!/usr/bin/env python3
"""order_compare_readers.failed_junit / failed_classes: the classes of failing JUnit test cases, found under any depth."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import order_compare_readers as readers  # noqa: E402
from seams.tool_files import Files  # noqa: E402

XML = ('<testsuite><testcase classname="a.A" name="ok"/><testcase classname="b.B" name="bad"><failure/></testcase>'
       '\n<testcase classname="c.C" name="err"><error/></testcase></testsuite>')


class FailedJunitTest(unittest.TestCase):
    def test_failure_and_error_cases_name_their_classes(self) -> None:
        self.assertEqual(["b.B", "c.C"], readers.failed_classes(XML))

    def test_reports_are_found_under_nested_directories_and_a_missing_one_names_nothing(self) -> None:
        files = Files.in_memory()
        files.write_text("results/debug/deep/TEST-a.xml", XML)
        files.write_text("results/notes.txt", XML)
        self.assertEqual(["b.B", "c.C"], readers.failed_junit(files, "results"))
        self.assertEqual([], readers.failed_junit(files, "results/absent"))


class FailedSuitesInTest(unittest.TestCase):
    def test_suites_under_each_heading_stop_at_the_first_other_line(self) -> None:
        log = "[info] x\n[error] Failed tests:\n[error] \ta.A\n[error] \tb.B\n[info] done\n[error] \tc.C\n"
        self.assertEqual(["a.A", "b.B"], readers.failed_suites_in(log))

    def test_a_log_with_bytes_that_are_no_utf8_is_still_read(self) -> None:
        files = Files.in_memory()
        files.make_directories(".")
        files.disk.write("/work/sbt.log", b"[error] Failed tests:\n[error] \ta.A\n\xff\n")
        self.assertEqual(["a.A"], readers.failed_suites(files, "sbt.log"))
        self.assertEqual([], readers.failed_suites(files, "absent.log"))


if __name__ == "__main__":
    unittest.main()
