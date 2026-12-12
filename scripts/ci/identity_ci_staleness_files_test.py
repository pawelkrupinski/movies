#!/usr/bin/env python3
"""identity_ci_staleness.Pipeline: the convergence paths file is read through Files (an in-memory checkout here), `dir/**`
becoming git's `dir/`, comments, blanks and `!` exclusions dropped, and an absent file no pathspec at all."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import identity_ci_staleness as staleness  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class PathspecsTest(unittest.TestCase):
    def test_a_directory_glob_is_git_s_directory_and_comments_and_exclusions_are_dropped(self) -> None:
        files = Files.in_memory()
        files.write_text("paths.txt", "# why\n\nidentity/src/main/**\nbuild.sbt  # the build\n!docs/**\n")
        self.assertEqual(["identity/src/main/", "build.sbt"], staleness.Pipeline._pathspecs(files, "paths.txt"))

    def test_an_absent_paths_file_names_no_path(self) -> None:
        self.assertEqual([], staleness.Pipeline._pathspecs(Files.in_memory(), "absent.txt"))


if __name__ == "__main__":
    unittest.main()
