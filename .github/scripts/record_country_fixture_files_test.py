#!/usr/bin/env python3
"""record_country_fixture's reads of the capture it just made, over in-memory Files: the count of its files (every
depth), its CAPTURE_DATE line, a missing capture directory and an empty one. The whole tool is
record_country_fixture_test.py's, black-box."""
from __future__ import annotations

import io
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import record_country_fixture as rcf  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402

ROOT = "/checkout"
RELATIVE = "test/resources/fixtures/today"


class NoRunner:
    def run(self, command: Command) -> int:
        raise AssertionError("verifying a capture runs nothing")

    def capture(self, command: Command) -> Captured:
        raise AssertionError("verifying a capture runs nothing")


class VerifiedTest(unittest.TestCase):
    def verify(self, files: Files) -> "tuple[object, str, str]":
        out, err = io.StringIO(), io.StringIO()
        counted = rcf.Recording(ROOT, {}, NoRunner(), files, out, err).verified(RELATIVE)
        return counted, out.getvalue(), err.getvalue()

    def test_counts_files_at_every_depth_and_says_the_capture_date(self) -> None:
        files = Files.in_memory()
        files.write_text(f"{ROOT}/{RELATIVE}/CAPTURE_DATE", "2026-11-22\n")
        files.write_text(f"{ROOT}/{RELATIVE}/a/b/page", "x")
        self.assertEqual(self.verify(files),
                         (2, f"Captured 2 fixture files into {RELATIVE} (2026-11-22 )\n", ""))

    def test_a_missing_capture_directory_fails_saying_so(self) -> None:
        self.assertEqual(self.verify(Files.in_memory()),
                         (None, "", f"find: {RELATIVE}: No such file or directory\n"))

    def test_an_empty_capture_fails_with_a_blank_date(self) -> None:
        files = Files.in_memory()
        files.make_directories(f"{ROOT}/{RELATIVE}")
        counted, out, err = self.verify(files)
        self.assertEqual((counted, out), (None, f"Captured 0 fixture files into {RELATIVE} ()\n"))
        self.assertIn("Recorder produced no fixture files", err)


if __name__ == "__main__":
    unittest.main()
