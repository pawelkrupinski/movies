#!/usr/bin/env python3
"""lane_handback_check.earlier_heads: the reflog's heads committed by the time a run was written, the lane's own head aside."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import lane_handback_check as check  # noqa: E402


class EarlierHeadsTest(unittest.TestCase):
    def test_only_heads_committed_by_the_run_and_not_the_lanes_head_are_kept_sorted(self) -> None:
        reflog = ["bbb 100", "aaa 90", "", "ccc 300", "head 50", "aaa 90"]
        self.assertEqual(["aaa", "bbb"], check.earlier_heads(reflog, 100.0, "head"))

    def test_a_reflog_with_nothing_earlier_gives_none(self) -> None:
        self.assertEqual([], check.earlier_heads(["ccc 300"], 100.0, "head"))


class ScriptAnswersTest(unittest.TestCase):
    def test_the_patch_id_is_the_first_word_or_none(self) -> None:
        self.assertEqual("abc", check.first_word("abc def\n"))
        self.assertIsNone(check.first_word("\n"))

    def test_paths_go_one_to_a_line_and_none_means_the_script_reads_its_own_range(self) -> None:
        self.assertEqual("a\nb\n", check.lines_input(["a", "b"]))
        self.assertIsNone(check.lines_input(None))
        self.assertIsNone(check.lines_input([]))

    def test_tooling_only_paths_are_left_out_of_what_main_gained(self) -> None:
        self.assertEqual(["worker/src/main/scala/A.scala"],
                         check.non_tooling(["docs/x.md", "worker/src/main/scala/A.scala", ".github/w.yml", "README.md"]))

    def test_the_countries_are_the_comma_separated_answer_without_the_empty_one(self) -> None:
        self.assertEqual({"pl", "uk"}, check.countries_of("pl,uk\n"))
        self.assertEqual(set(), check.countries_of("\n"))


if __name__ == "__main__":
    unittest.main()
