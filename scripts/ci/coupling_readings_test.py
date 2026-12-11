#!/usr/bin/env python3
"""The pure readings of the coupling ratchet's files: couplingReport's fanouts text and the data-bucket refusal's lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import coupling_rows  # noqa: E402
import coupling_verdicts  # noqa: E402


class CouplingReadingsTest(unittest.TestCase):
    def test_fanouts_text_gives_each_class_its_count_and_its_named_targets(self) -> None:
        counts, targets = coupling_rows.parse_fanouts("a.A\t3\tb.B,c.C\nnot a row\nd.D\t1\n")
        self.assertEqual({"a.A": 3, "d.D": 1}, counts)
        self.assertEqual({"a.A": {"b.B", "c.C"}}, targets)

    def test_the_data_bucket_notice_is_empty_without_a_flip_and_lists_each_type_otherwise(self) -> None:
        self.assertEqual([], coupling_verdicts.data_bucket_notice([]))
        lines = coupling_verdicts.data_bucket_notice(["a.A", "b.B"])
        self.assertTrue(lines[0].startswith("A TYPE MOVED INTO THE DATA BUCKET"))
        self.assertEqual(["  - a.A was a collaborator, is data", "  - b.B was a collaborator, is data"], lines[1:])

    def test_the_sides_are_the_file_unless_it_holds_conflict_markers_and_each_stage_git_has(self) -> None:
        mine, theirs = "fanout\ta.A\t3\n", "fanout\ta.A\t5\n"
        conflicted = "<<<<<<< ours\n" + mine + "=======\n" + theirs + ">>>>>>> theirs\n"
        self.assertEqual([{("fanout", "a.A"): 3}, {("fanout", "a.A"): 5}], coupling_rows.sides_from(mine, [None, theirs, None]))
        self.assertEqual([{("fanout", "a.A"): 5}], coupling_rows.sides_from(conflicted, [None, theirs, None]))
        self.assertEqual([], coupling_rows.sides_from(None, [None, None, None]))


if __name__ == "__main__":
    unittest.main()
