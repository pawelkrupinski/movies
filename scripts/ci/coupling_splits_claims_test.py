#!/usr/bin/env python3
"""scripts/ci/coupling_splits.py: the split claims read out of a range's trailer log, without git."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import coupling_splits  # noqa: E402


class ClaimsOfTest(unittest.TestCase):
    def test_each_commits_split_trailers_name_the_class_and_its_pieces(self) -> None:
        log = ("\x00split of Big into A, B\x1eexempt Other -- why\x1e"
               "\x00split of Lone\x00\x00unrelated trailer")
        self.assertEqual([("Big", ["A", "B"]), ("Lone", [])], coupling_splits.claims_of(log))

    def test_a_log_with_no_trailers_claims_nothing(self) -> None:
        self.assertEqual([], coupling_splits.claims_of("\x00\x00"))


class JudgedLineTest(unittest.TestCase):
    def explanation(self, why: list) -> "coupling_splits.SplitExplanation":
        return coupling_splits.SplitExplanation("p.Big", 12, ["A"], {"A": 7}, {"x", "y"}, set(), [], why)

    def test_an_honest_split_is_a_note_of_its_references_within_the_frozen_row(self) -> None:
        self.assertEqual((True, "split of p.Big (12) into A 7: their references (2) within p.Big's 12"),
                         coupling_splits.judged_line("p.Big", self.explanation([])))

    def test_a_refused_split_lists_every_reason(self) -> None:
        self.assertEqual((False, "split of p.Big (12) into A 7: r1; r2"),
                         coupling_splits.judged_line("p.Big", self.explanation(["r1", "r2"])))


if __name__ == "__main__":
    unittest.main()
