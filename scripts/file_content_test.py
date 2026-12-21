#!/usr/bin/env python3
"""scripts/file_content.py: a file a command was to write counts only when it is there and holds a byte."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from file_content import has_content  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class HasContentTest(unittest.TestCase):
    def test_a_missing_file_has_none(self) -> None:
        self.assertFalse(has_content(Files.in_memory(), "/work/out"))

    def test_an_empty_file_has_none(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/out", "")
        self.assertFalse(has_content(files, "/work/out"))

    def test_a_filled_file_has_some(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/out", "x")
        self.assertTrue(has_content(files, "/work/out"))

    def test_a_directory_is_no_file(self) -> None:
        files = Files.in_memory()
        files.make_directories("/work/d")
        self.assertFalse(has_content(files, "/work/d"))


if __name__ == "__main__":
    unittest.main()
