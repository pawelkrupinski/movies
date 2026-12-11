#!/usr/bin/env python3
"""The pure decisions of the drift check's judge, store and replay modules (identity_drift_check_judge.py,
_store.py, _replay.py): what was inside their effectful methods before they were split off."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import identity_drift_check_judge as judge  # noqa: E402
import identity_drift_check_replay as replay  # noqa: E402
import identity_drift_check_store as store  # noqa: E402


class DifferentialTest(unittest.TestCase):
    def test_a_seed_with_new_flips_is_red_and_the_counts_add_up(self) -> None:
        result = judge.Differential()
        result.add("1", 2, 1, 0)
        result.add("2", 0, 3, 4)
        self.assertEqual((2, 4, 4), (result.new, result.pre, result.removed))
        self.assertEqual((["1"], ["2"]), (result.red, result.calm))
        self.assertEqual("1\n2\n", result.seed_lines())

    def test_the_backlog_notice_only_when_a_flip_is_in_the_base_too(self) -> None:
        result = judge.Differential()
        self.assertIsNone(result.backlog_notice("1"))
        result.add("1", 0, 2, 0)
        notice = result.backlog_notice("1")
        self.assertIsNotNone(notice)
        self.assertTrue((notice or "").startswith("2 pre-existing (backlog) flip(s) on seed(s) 1"))

    def test_the_summary_line_of_the_diff_is_read_whatever_order_its_counts_come_in(self) -> None:
        self.assertEqual((3, 5, 7), judge.diff_counts("drift diff: new=3 pre-existing=5 removed=7"))

    def test_the_base_argument_names_the_same_code_or_the_base_flips(self) -> None:
        self.assertEqual((["--same-code"], "base abcdefabcdef (the same identity code: nothing replayed twice)"),
                         judge.diff_side("same-code", "abcdefabcdef123", "/out/flips.tsv"))
        self.assertEqual((["--base", "/out/flips.tsv"], "base abcdefabcdef (resolved)"),
                         judge.diff_side("resolved", "abcdefabcdef123", "/out/flips.tsv"))


class ReportsTest(unittest.TestCase):
    def test_only_the_scenario_lines_are_kept(self) -> None:
        self.assertEqual("scenario: a\nscenario: b\n", judge.scenario_lines("scenario: a\nnoise\nscenario: b\n"))

    def test_the_reproducer_adds_each_slice_relative_to_the_checkout(self) -> None:
        said = judge.reproduction("uk", "/w", "1,2", "/w/test/s1.tsv\n\n/elsewhere/s2.tsv\n")
        self.assertEqual("IdentityDrift uk --seed 1,2; slice: IdentityDrift uk --slice test/s1.tsv --seed 1,2"
                         "; slice: IdentityDrift uk --slice /elsewhere/s2.tsv --seed 1,2", said)
        self.assertEqual("IdentityDrift uk --seed 3", judge.reproduction("uk", "/w", "3", ""))


class StoreTest(unittest.TestCase):
    def test_the_recording_key_moves_with_every_input(self) -> None:
        base = store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 1"])
        self.assertEqual(24, len(base))
        self.assertEqual(base, store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 1"]))
        for other in (store.recording_digest("us", ["a", "b", "c"], [b"x"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "d"], [b"x"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "c"], [b"y"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 2"])):
            self.assertNotEqual(base, other)

    def test_a_result_is_stored_once_and_only_when_there_is_a_store_and_something_to_store(self) -> None:
        self.assertTrue(store.worth_keeping("rel", True, 10, False))
        for args in (("", True, 10, False), ("rel", False, 0, False), ("rel", True, 0, False), ("rel", True, 10, True)):
            self.assertFalse(store.worth_keeping(*args), args)

    def test_the_kind_is_the_asset_name_after_drift(self) -> None:
        self.assertEqual("flips", store.asset_kind("drift-flips-uk-1-abc.tsv.gz"))


class GuardTest(unittest.TestCase):
    def test_only_a_running_guard_with_no_reason_is_idle(self) -> None:
        self.assertTrue(replay.guard_idle(False, True))
        self.assertFalse(replay.guard_idle(True, True))
        self.assertFalse(replay.guard_idle(False, False))


if __name__ == "__main__":
    unittest.main()
