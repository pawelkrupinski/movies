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


class FakeGate:
    """A governor that grants what is asked, minus `short`."""
    slot = ""

    def __init__(self, governing: bool, short: int = 0) -> None:
        self.governing, self.short, self.asked = governing, short, []  # type: bool, int, list

    def governs(self) -> bool:
        return self.governing

    def width(self, label: str, job: str, want: int, mem: str = "1", fixed: bool = False) -> int:
        self.asked.append((label, job, want, mem))
        return want - self.short

    def governor_output(self, args):  # type: ignore[no-untyped-def]
        return None

    def gov_class(self, label: str) -> str:
        return "test"


class GovernTest(unittest.TestCase):
    def test_no_tests_or_no_governor_leaves_the_pool_as_wide_as_jobs(self) -> None:
        env: dict = {}
        self.assertEqual(script_tests_run.Width(4), script_tests_run.govern(None, None, env, "/r", 4, ["a"]))  # type: ignore[arg-type]
        gate = FakeGate(False)
        self.assertEqual(script_tests_run.Width(4), script_tests_run.govern(None, gate, env, "/r", 4, ["a"]))  # type: ignore[arg-type]
        self.assertEqual(script_tests_run.Width(4), script_tests_run.govern(None, FakeGate(True), env, "/r", 4, []))  # type: ignore[arg-type]
        self.assertEqual([], gate.asked)

    def test_a_governor_is_asked_for_min_jobs_and_tests_cores_and_the_slot_variable_dropped(self) -> None:
        env = {"KINOWO_JVM_SLOT_HELD": "1"}
        gate = FakeGate(True)
        width = script_tests_run.governed_width(gate, env, 4, 2, [1, 1])  # type: ignore[arg-type]
        self.assertEqual([("run-script-tests", "script-tests", 2, "2")], gate.asked)
        self.assertEqual(script_tests_run.Width(4, 1), width)
        self.assertEqual({}, env)

    def test_the_wide_tests_extra_cores_are_asked_for_unless_the_machine_has_too_few(self) -> None:
        self.assertEqual(3, script_tests_run.spare_cores([3, 1, 2], 3, 100))
        self.assertEqual(0, script_tests_run.spare_cores([3, 1, 2], 3, 5))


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
