#!/usr/bin/env python3
"""The decisions of store_screenshots_common.py the drivers' black-box tests reach only through a device or a backend."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import store_screenshots_common as common  # noqa: E402


class DecisionsTest(unittest.TestCase):
    def test_a_lock_is_refused_only_while_its_holder_lives(self) -> None:
        self.assertIn("pid 42", common.refusal("42", True, "android"))
        self.assertIn("kill 42", common.refusal("42", True, "android"))
        self.assertEqual("", common.refusal("42", False, "android"))
        self.assertEqual("", common.refusal("", True, "android"))

    def test_the_next_shot_follows_the_highest_numbered_png_numerically(self) -> None:
        self.assertEqual(11, common.after_highest(["009.png", "10.png", "notes.txt", "x.png"]))
        self.assertEqual(1, common.after_highest([]))

    def test_the_noise_tail_is_the_last_five_lines_or_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            noise = os.path.join(directory, "noise")
            self.assertEqual("", common.noise_tail(noise))
            with open(noise, "w") as f:
                f.write("".join(f"line {n}\n" for n in range(8)))
            self.assertEqual("".join(f"line {n}\n" for n in range(3, 8)), common.noise_tail(noise))
            open(noise, "w").close()
            self.assertEqual("", common.noise_tail(noise))
            self.assertEqual("", common.noise_tail(""))

    def test_only_the_shots_that_exist_are_kept(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            there = os.path.join(directory, "001.png")
            open(there, "w").close()
            self.assertEqual([there], common.existing([there, os.path.join(directory, "002.png")]))

    def test_top_reads_its_country_count_and_start_rank_with_defaults(self) -> None:
        self.assertEqual(("uk", 5, 11), common.top_request(["uk", "5", "11"]))
        self.assertEqual(("pl", 10, 1), common.top_request(["pl"]))
        self.assertEqual(("", 10, 1), common.top_request([]))
        self.assertEqual(("uk", 5, None), common.top_request(["uk", "5", "0"]))

    def test_top_numbers_its_rows_by_absolute_rank(self) -> None:
        self.assertEqual(["2 uk cities from rank 11 by live film count (40 total):",
                          "   11.  120  london                 London",
                          "   12.   99  leeds                  Leeds"],
                         common.top_table("uk", 2, 11, 40, [(120, "london", "London"), (99, "leeds", "Leeds")]))


if __name__ == "__main__":
    unittest.main()
