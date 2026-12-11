#!/usr/bin/env python3
"""The pure decisions of convergence_fill_folds.py: which gap lines an origin's refusals drop, the env windows and what
the next fold deletes."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import convergence_fill_folds as folds  # noqa: E402


class FillFoldValuesTest(unittest.TestCase):
    def test_tabbed_lines_are_counted(self) -> None:
        self.assertEqual(2, folds.count_tabbed(["a\tb\n", "no tab\n", "c\t\n"]))

    def test_keys_are_the_first_column_of_tabbed_lines(self) -> None:
        self.assertEqual({"k1", "k2"}, folds.keys_of("k1\tx\nplain\nk2\t\n"))

    def test_without_keys_drops_the_refused_lines_and_keeps_the_rest(self) -> None:
        lines = ["k1\turl\n", "k2\turl\n", "k3\n"]
        self.assertEqual(["k2\turl\n"], folds.without_keys(lines, {"k1", "k3"}))

    def test_windows_default_when_unset_or_empty_and_zero_keeps_none(self) -> None:
        self.assertEqual((4, 4, 0, 7), (folds.kept_fills(None), folds.kept_fills(""), folds.kept_fills("0"), folds.kept_fills("7")))
        self.assertEqual((12, 12, 3), (folds.fold_threshold(None), folds.fold_threshold(""), folds.fold_threshold("3")))
        self.assertEqual(["c", "d"], folds.last_refused(["a", "b", "c", "d"], 2))
        self.assertEqual([], folds.last_refused(["a", "b"], 0))
        self.assertEqual(("", "z"), (folds.newest_of([]), folds.newest_of(["y", "z"])))

    def test_what_the_next_fold_deletes_is_everything_before_the_previous_fold(self) -> None:
        names = ["f1", "f2-folded.tar.zst", "f3", "f4"]
        self.assertEqual(["f1"], folds.before_fold(names))
        self.assertEqual([], folds.before_fold(["f1", "f2"]))


if __name__ == "__main__":
    unittest.main()
