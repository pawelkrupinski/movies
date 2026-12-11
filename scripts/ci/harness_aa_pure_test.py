#!/usr/bin/env python3
"""harness_aa's range and path decisions: which commit the diff starts from, and which changed paths are harness paths."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import harness_aa  # noqa: E402


class RangeBaseTest(unittest.TestCase):
    def test_since_when_it_is_an_ancestor_else_the_parent(self) -> None:
        self.assertEqual("abc", harness_aa.range_base("head", "abc", True))
        self.assertEqual("head^", harness_aa.range_base("head", "abc", False))
        self.assertEqual("head^", harness_aa.range_base("head", "", True))


class WatchedHitsTest(unittest.TestCase):
    def test_changed_paths_under_a_watched_prefix_come_sorted(self) -> None:
        diff = "scripts/ci/b.py\ndocs/x.md\n\nscripts/ci/a.py\n.github/z.yml\n"
        self.assertEqual(["scripts/ci/a.py", "scripts/ci/b.py"], harness_aa.watched_hits(diff, ["scripts/ci/"]))
        self.assertEqual([], harness_aa.watched_hits("", ["scripts/ci/"]))


if __name__ == "__main__":
    unittest.main()
