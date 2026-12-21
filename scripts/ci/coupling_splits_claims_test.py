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


class ClaimJudgementStepsTest(unittest.TestCase):
    def test_a_claim_names_its_pieces_else_takes_the_rows_the_range_adds(self) -> None:
        self.assertEqual(["a.A", "x.Missing"], coupling_splits.chosen_pieces(["A", "x.Missing"], {"a.A"}, ["z.Z"]))
        self.assertEqual(["z.Z"], coupling_splits.chosen_pieces([], {"a.A"}, ["z.Z"]))

    def test_an_honest_claim_admits_its_pieces_and_a_dishonest_one_only_its_refusal(self) -> None:
        admitted = coupling_splits.admission(True, "note", ["p"], {"pkg"})
        refused = coupling_splits.admission(False, "why", ["p"], {"pkg"})
        self.assertEqual((["p"], {"pkg"}, "note", ""), tuple(admitted))
        self.assertEqual(([], set(), "", "why"), tuple(refused))

    def test_the_claims_fold_into_unions_and_ordered_notes_and_refusals(self) -> None:
        one = coupling_splits.Judged(["a"], {"p"}, "n1", "")
        two = coupling_splits.Judged([], set(), "", "r1")
        three = coupling_splits.Judged(["b"], {"q"}, "n2", "")
        self.assertEqual(({"a", "b"}, {"p", "q"}, ["n1", "n2"], ["r1"]), coupling_splits.folded([one, two, three]))
        self.assertEqual((set(), set(), [], []), coupling_splits.folded([]))


if __name__ == "__main__":
    unittest.main()
