#!/usr/bin/env python3
"""scripts/claude-hooks/handback_guard.py: the pure decision, then the hook end to end (an event on stdin, a state file)."""
from __future__ import annotations

import calendar
import json
import os
import subprocess
import sys
import tempfile
import time
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import handback_guard as guard  # noqa: E402

NOW = 1_000_000.0
WT = "/Users/x/projects/wt/movies-lane"


def change(state: str = "queued", age: float = 600, worktree: str = WT) -> dict:
    return {"id": "c1", "state": state, "entered_at": NOW - age, "worktree": worktree}


def snapshot_row(stamp: str, state: str = "checking") -> dict:
    """A row as agentctl's state.json snapshot writes it: id, state, deadline, worktree; no submission time."""
    return {"id": f"{stamp}-movies-lane-abc123", "state": state, "deadline": 0, "worktree": WT}


def state(*changes: dict, tick_age: float = 5) -> dict:
    return {"tick_at": NOW - tick_age, "changes": list(changes)}


class DecideTest(unittest.TestCase):
    def test_blocks_each_open_state_of_its_own_change(self) -> None:
        for name in ("queued", "checking", "checked", "pushing"):
            verdict = guard.decide(state(change(name)), WT, NOW)
            self.assertTrue(verdict.block, name)
            self.assertIn("agentctl wait run c1", verdict.message)

    def test_a_subdirectory_of_the_worktree_is_the_same_lane(self) -> None:
        self.assertTrue(guard.decide(state(change()), WT + "/scripts", NOW).block)

    def test_another_lanes_change_or_a_sibling_prefix_is_not_blocked(self) -> None:
        self.assertFalse(guard.decide(state(change(worktree="/other/wt")), WT, NOW).block)
        self.assertFalse(guard.decide(state(change()), WT + "-two", NOW).block)

    def test_no_change_allows_silently(self) -> None:
        self.assertEqual(guard.decide(state(), WT, NOW), guard.Verdict(False, ""))

    def test_a_landed_change_allows(self) -> None:
        self.assertFalse(guard.decide(state(change("landed")), WT, NOW).block)

    def test_a_waiting_change_allows_and_says_why(self) -> None:
        verdict = guard.decide(state(change("waiting")), WT, NOW)
        self.assertFalse(verdict.block)
        self.assertIn("red main", verdict.message)

    def test_an_old_change_allows_and_says_why(self) -> None:
        verdict = guard.decide(state(change(age=guard.MAX_CHANGE_SECONDS + 1)), WT, NOW)
        self.assertFalse(verdict.block)
        self.assertIn("over 3 h", verdict.message)

    def test_unreadable_or_stale_state_allows_and_says_why(self) -> None:
        self.assertFalse(guard.decide(None, WT, NOW).block)
        self.assertIn("unreadable", guard.decide(None, WT, NOW).message)
        stale = guard.decide(state(change(), tick_age=guard.STALE_STATE_SECONDS + 1), WT, NOW)
        self.assertFalse(stale.block)
        self.assertIn("not ticked", stale.message)

    def test_a_snapshot_row_is_aged_by_the_stamp_of_its_id(self) -> None:
        now = float(calendar.timegm((2026, 12, 9, 15, 0, 0)))
        fresh = guard.decide({"tick_at": now, "changes": [snapshot_row("20261209-143924")]}, WT, now)
        self.assertTrue(fresh.block)
        old = guard.decide({"tick_at": now, "changes": [snapshot_row("20261209-100000")]}, WT, now)
        self.assertFalse(old.block)
        self.assertIn("over 3 h", old.message)

    def test_a_row_with_no_age_blocks_rather_than_guesses_old(self) -> None:
        row = {"id": "weird", "state": "queued", "worktree": WT}
        self.assertTrue(guard.decide(state(row), WT, NOW).block)

    def test_a_linked_path_and_its_target_are_one_worktree(self) -> None:
        row = dict(change(), worktree="/vol/lane")
        verdict = guard.decide(state(row), "/link/lane/scripts", NOW, lambda path: path.replace("/link/lane", "/vol/lane"))
        self.assertTrue(verdict.block)

    def test_a_malformed_changes_field_allows(self) -> None:
        self.assertFalse(guard.decide({"tick_at": NOW, "changes": "x"}, WT, NOW).block)


class HookTest(unittest.TestCase):
    def run_hook(self, doc: object, cwd: str) -> subprocess.CompletedProcess[str]:
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "state.json")
            with open(path, "w") as out:
                out.write(doc if isinstance(doc, str) else json.dumps(doc))
            env = dict(os.environ, AGENTCTL_STATE_FILE=path)
            event = json.dumps({"hook_event_name": "SubagentStop", "cwd": cwd})
            return subprocess.run([sys.executable, os.path.join(HERE, "handback_guard.py")], input=event, text=True,
                                  capture_output=True, env=env, check=False)

    def test_blocks_with_exit_2_and_the_reason(self) -> None:
        done = self.run_hook({"tick_at": time.time(), "changes": [{"id": "c9", "state": "checking", "entered_at": time.time(), "worktree": WT}]}, WT)
        self.assertEqual(done.returncode, 2)
        self.assertIn("c9", done.stderr)

    def test_garbage_state_allows(self) -> None:
        self.assertEqual(self.run_hook("not json", WT).returncode, 0)


if __name__ == "__main__":
    unittest.main()
