#!/usr/bin/env python3
"""The pure steps of the script-test pool, run and Linux slots: what is pending, how many burners, which slot attempt held.

    python3 scripts/lib/script_tests/script_tests_steps_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests import script_tests_linux, script_tests_pool, script_tests_run  # noqa: E402


class PoolStepsTest(unittest.TestCase):
    def test_runs_are_pending_while_any_is_going_or_to_start(self) -> None:
        self.assertTrue(script_tests_pool.pending([object()], []))  # type: ignore[list-item]
        self.assertTrue(script_tests_pool.pending([], [1]))
        self.assertFalse(script_tests_pool.pending([], []))


class RunStepsTest(unittest.TestCase):
    def test_burners_follow_the_flag_else_the_cores_else_two(self) -> None:
        self.assertEqual(3, script_tests_run.burner_count("3", 8))
        self.assertEqual(8, script_tests_run.burner_count("", 8))
        self.assertEqual(2, script_tests_run.burner_count("", 0))


class SlotStepsTest(unittest.TestCase):
    def test_a_failed_sync_still_holds_the_slot_and_only_none_means_busy(self) -> None:
        self.assertTrue(script_tests_linux.held("/tree"))
        self.assertTrue(script_tests_linux.held(""))
        self.assertFalse(script_tests_linux.held(None))

    def test_a_synced_slot_is_its_tree_and_a_failed_sync_the_empty_string(self) -> None:
        self.assertEqual("/t", script_tests_linux.held_tree("/t", True))
        self.assertEqual("", script_tests_linux.held_tree("/t", False))

    def test_the_triple_is_returned_only_when_a_slot_was_taken(self) -> None:
        free = type("S", (), {"take": lambda self: "/t"})()
        busy = type("S", (), {"take": lambda self: None})()
        self.assertEqual(("d", "i", free), script_tests_linux.claimed("d", "i", free))  # type: ignore[arg-type]
        self.assertIsNone(script_tests_linux.claimed("d", "i", busy))  # type: ignore[arg-type]


if __name__ == "__main__":
    unittest.main()
