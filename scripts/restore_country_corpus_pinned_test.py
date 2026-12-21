#!/usr/bin/env python3
"""The pure reading of scripts/restore_country_corpus.py's pin: the pair `convergence-setup.sh pinned` printed, or why it failed."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import restore_country_corpus as r  # noqa: E402
from tool_process import Captured  # noqa: E402


class PinnedPairTest(unittest.TestCase):
    def test_three_words_are_the_corpus_run_the_tree_and_the_fills(self) -> None:
        self.assertEqual(r.Pair("1", "tree", "fill"), r.pinned_pair(Captured(0, "1 tree fill\n", ""), "pl", "tag"))

    def test_missing_trailing_words_are_empty(self) -> None:
        self.assertEqual(r.Pair("1", "", ""), r.pinned_pair(Captured(0, "1\n", ""), "pl", "tag"))

    def test_exit_2_says_the_marker_is_malformed(self) -> None:
        with self.assertRaisesRegex(r.Failed, "hermetic-pl.txt is malformed"):
            r.pinned_pair(Captured(2, "", ""), "pl", "tag")

    def test_another_failure_names_the_release_and_the_marker(self) -> None:
        with self.assertRaisesRegex(r.Failed, "could not read release tag for hermetic-pl.txt"):
            r.pinned_pair(Captured(1, "", ""), "pl", "tag")

    def test_an_empty_answer_says_no_pair_is_pinned(self) -> None:
        with self.assertRaisesRegex(r.Failed, "no recorded pair pinned for pl"):
            r.pinned_pair(Captured(0, "\n", ""), "pl", "tag")


if __name__ == "__main__":
    unittest.main()
