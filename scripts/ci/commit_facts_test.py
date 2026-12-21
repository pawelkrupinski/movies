#!/usr/bin/env python3
"""commit_facts.trailers_of: the trailers a commit's git output makes."""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in ("", "../lib")]
import commit_facts  # noqa: E402


class CommitFactsTest(unittest.TestCase):
    def test_trailers_are_keyed_by_lower_cased_name_and_a_valueless_line_names_none(self) -> None:
        text = "Fixes-Red: 1\nFixes-Red: 2\nCoupling: why: more\nEmpty:\nno colon\n"
        self.assertEqual({"fixes-red": ["1", "2"], "coupling": ["why: more"]}, commit_facts.trailers_of(text))


class NamesTest(unittest.TestCase):
    def test_a_root_commit_lists_through_diff_tree_and_the_rest_against_the_parent(self) -> None:
        self.assertEqual(["diff", "--name-only", "--no-renames", "abc^", "abc"], commit_facts.names_command("abc", True))
        self.assertEqual("diff-tree", commit_facts.names_command("abc", False)[0])

    def test_names_are_the_distinct_nonblank_lines(self) -> None:
        self.assertEqual({"a", "b"}, commit_facts.name_set("a\n\nb\na\n"))


if __name__ == "__main__":
    unittest.main()
