#!/usr/bin/env python3
"""scripts/py-quality/report.py's pure decisions: which first lines make a Python tool, which files pyright is asked about,
the rows its counts become, a --paths file's entries."""
from __future__ import annotations

import argparse
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pyright  # noqa: E402
import report  # noqa: E402
import py_quality_ratchet  # noqa: E402
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from seams.tool_files import Files  # noqa: E402

DEBT, OTHER = py_quality_ratchet.DEBT, py_quality_ratchet.OTHER


class ReportValuesTest(unittest.TestCase):
    def test_a_shebang_naming_python_makes_a_python_tool(self) -> None:
        self.assertTrue(report.python_shebang(b"#!/usr/bin/env python3\n"))
        self.assertFalse(report.python_shebang(b"#!/bin/bash\n"))
        self.assertFalse(report.python_shebang(b"import python\n"))
        self.assertFalse(report.python_shebang(b""))

    def test_a_file_that_cannot_be_read_has_no_first_line(self) -> None:
        self.assertEqual(b"", report.first_line("/nonexistent", "tool"))

    def test_the_pushs_own_files_among_the_known_ones_are_asked(self) -> None:
        files = ["a.py", "b.py", "c.py"]
        self.assertEqual(files, report.asked_files(files, None))
        self.assertEqual(["b.py"], report.asked_files(files, ["b.py", "gone.py"]))

    def test_counts_become_rows_and_a_push_carries_the_debt_of_the_files_it_did_not_measure(self) -> None:
        counts = {DEBT: {"a.py": 2}, OTHER: {}}
        baseline = {(DEBT, "a.py"): 5.0, (DEBT, "b.py"): 3.0, (OTHER, "b.py"): 1.0}
        self.assertEqual([(DEBT, "a.py", 2)], report.pyright_row_set(counts, None, baseline))
        self.assertEqual([(DEBT, "a.py", 2), (DEBT, "b.py", 3.0)], report.pyright_row_set(counts, ["a.py"], baseline))

    def test_a_paths_file_lists_each_nonblank_line_stripped(self) -> None:
        self.assertEqual(["a.py", "b/c.py"], report.paths_in(" a.py \n\n b/c.py\n  \n"))

    def test_the_rows_are_written_tab_separated_and_the_paths_file_read_from_the_disk(self) -> None:
        disk = Files.in_memory()
        report.write_rows("/o/over-limit.tsv", [("limit", "cognitive", 10.0), ("cyclomatic", "a.py:f", 12.0)], disk)
        self.assertEqual("limit\tcognitive\t10\ncyclomatic\ta.py:f\t12\n", disk.read_text("/o/over-limit.tsv"))
        disk.write_text("/p.txt", "a.py\n\nb.py\n")
        self.assertEqual((["a.py", "b.py"], None), (report.read_paths("/p.txt", disk), report.read_paths(None, disk)))

    def test_the_out_directory_is_the_one_asked_made_or_a_new_scratch_one(self) -> None:
        disk = Files.in_memory()
        self.assertEqual("/o/x", report.out_directory(argparse.Namespace(out="/o/x"), disk))
        self.assertTrue(disk.is_dir("/o/x"))
        scratch = report.out_directory(argparse.Namespace(out=None), disk)
        self.assertTrue(disk.is_dir(scratch))

    def test_pyrights_errors_count_by_kind_and_file_and_a_staged_copy_counts_under_its_original(self) -> None:
        report_json = {"generalDiagnostics": [
            {"severity": "error", "file": "/r/a.py", "rule": "reportArgumentType"},
            {"severity": "error", "file": "/scratch/tool.extensionless.py", "rule": "reportMissingParameterType"},
            {"severity": "warning", "file": "/r/a.py", "rule": "reportArgumentType"}]}
        staged = pyright.staged_copies("/scratch", ["a.py", "tool"])
        self.assertEqual({"/scratch/tool" + pyright.STAGED: "tool"}, staged)
        counts = pyright.error_counts(report_json, "/r", ["a.py", "tool"], ["d", "o"], staged,
                                      lambda rule: "d" if rule == "reportMissingParameterType" else "o")
        self.assertEqual({"d": {"a.py": 0, "tool": 1}, "o": {"a.py": 1, "tool": 0}}, counts)


if __name__ == "__main__":
    unittest.main()
