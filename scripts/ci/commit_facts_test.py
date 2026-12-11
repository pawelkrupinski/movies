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


if __name__ == "__main__":
    unittest.main()
