#!/usr/bin/env python3
"""ios_release's file reads through the Files it is handed, over the in-memory implementation."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import ios_release as release  # noqa: E402
from seams.tool_files import Files  # noqa: E402

PROJECT = f"{release.REPO_ROOT}/ios/Kinowo.xcodeproj/project.pbxproj"


class BuildNumberTest(unittest.TestCase):
    def test_the_build_number_is_read_from_the_project_file(self) -> None:
        files = Files.in_memory()
        files.write_text(PROJECT, "CURRENT_PROJECT_VERSION = 42;\n")
        self.assertEqual("42", release.build_number(files))

    def test_a_missing_project_file_has_no_build_number(self) -> None:
        self.assertEqual("", release.build_number(Files.in_memory()))


if __name__ == "__main__":
    unittest.main()
