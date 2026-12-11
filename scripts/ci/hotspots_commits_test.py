#!/usr/bin/env python3
"""hotspots.commits_of: `git log --numstat` text into each commit's production sources and their changed lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import hotspots  # noqa: E402

SRC = "web/src/main/scala/controllers/A.scala"


class CommitsOfTest(unittest.TestCase):
    def test_lines_added_and_deleted_sum_per_source_and_a_commit_without_production_changes_is_dropped(self) -> None:
        log = f"\x00\n3\t2\t{SRC}\n1\t1\tdocs/x.md\n\x00\n-\t-\t{SRC}\n\x00\n4\t0\t{SRC}\n6\t0\t{SRC}\n"
        self.assertEqual([{SRC: 5}, {SRC: 10}], hotspots.commits_of(log))

    def test_no_log_no_commits(self) -> None:
        self.assertEqual([], hotspots.commits_of(""))


if __name__ == "__main__":
    unittest.main()
