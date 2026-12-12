#!/usr/bin/env python3
"""The report lookups of coverage-touched and mutation-check over an in-memory checkout (the black-box cases in
coverage_touched_test.py and mutation_check_test.py hold the whole tools). Run: python3 scripts/touched_reports_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import coverage_touched  # noqa: E402
import mutation_check  # noqa: E402
from code_tools.touched_tree import TouchedTree  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import SubprocessRunner  # noqa: E402


class TouchedReportsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory("/")

    def test_the_scoverage_report_is_found_below_the_target_and_none_without_a_target(self) -> None:
        self.files.write_text("/t/scrapers/target/scala-3/scoverage-report/scoverage.xml", "<a/>")
        self.files.write_text("/t/scrapers/target/scala-3/scoverage-data/scoverage.xml", "<b/>")
        self.assertEqual("/t/scrapers/target/scala-3/scoverage-report/scoverage.xml",
                         coverage_touched.scoverage_xml(self.files, "/t/scrapers/target"))
        self.assertIsNone(coverage_touched.scoverage_xml(self.files, "/t/worker/target"))

    def test_each_instrumented_modules_report_is_listed_and_kept_under_out(self) -> None:
        self.files.write_text("/t/scrapers/target/scala-3/scoverage-report/scoverage.xml", "<a/>")
        tree = TouchedTree("coverage-touched", SubprocessRunner(), {}, self.files, out="/out", tree="/t")
        found = coverage_touched.kept_reports(tree, ["scrapers", "worker"])
        self.assertEqual(["--xml", "/t/scrapers/target/scala-3/scoverage-report/scoverage.xml"], found)
        self.assertEqual("<a/>", self.files.read_text("/out/scoverage-scrapers.xml"))
        self.assertFalse(self.files.exists("/out/scoverage-worker.xml"))

    def test_the_newest_stryker_report_is_the_last_by_path_and_none_without_one(self) -> None:
        self.files.write_text("/r/2026-01-01/report.json", "{}")
        self.files.write_text("/r/2026-02-01/report.json", "{}")
        self.files.write_text("/r/2026-03-01/other.json", "{}")
        self.assertEqual("/r/2026-02-01/report.json", mutation_check.newest_report(self.files, "/r"))
        self.assertIsNone(mutation_check.newest_report(self.files, "/none"))


if __name__ == "__main__":
    unittest.main()
