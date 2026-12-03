#!/usr/bin/env python3
"""scripts/ci/drift_debounce.py: when main's run leaves its drift rows out (defer), when the tail dispatches a run that
covers them (due), and both commands over a fake forge and dispatcher. Run: python3 scripts/ci/drift_debounce_test.py"""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from datetime import datetime, timezone
from typing import Any, Dict, List, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import drift_debounce as debounce  # noqa: E402

NOW = datetime(2026, 12, 3, 12, 0, tzinfo=timezone.utc).timestamp()
DRIFT_JOBS = [{"name": "leg (poland) / takes (poland)", "conclusion": "success"},
              {"name": "leg (poland) / takes-drift-1 (poland)", "conclusion": "success"}]
TAKES_JOBS = [{"name": "leg (poland) / takes (poland)", "conclusion": "success"}]


def run(run_id: int, minutes_ago: float, conclusion: str = "success", status: str = "completed") -> Dict[str, Any]:
    ended = datetime.fromtimestamp(NOW - minutes_ago * 60, tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    return {"databaseId": run_id, "headSha": f"{run_id:040d}", "status": status, "conclusion": conclusion, "updatedAt": ended}


def replayed(*ids: int) -> debounce.Ran:
    """The runs `ids` replayed the drift rows; every other left them out."""
    return lambda r: int(r["databaseId"]) in ids


class RanDriftTest(unittest.TestCase):
    def test_a_drift_row_run_to_a_verdict_is_a_replay(self) -> None:
        self.assertTrue(debounce.ran_drift(DRIFT_JOBS))
        self.assertTrue(debounce.ran_drift([{"name": "takes-drift-2 (spain)", "conclusion": "failure"}]))

    def test_takes_rows_alone_or_a_skipped_drift_row_are_none(self) -> None:
        self.assertFalse(debounce.ran_drift(TAKES_JOBS))
        self.assertFalse(debounce.ran_drift([{"name": "leg (poland) / takes-drift-1 (poland)", "conclusion": "skipped"}]))

    def test_an_unread_job_list_is_unknown(self) -> None:
        self.assertIsNone(debounce.ran_drift(None))


class DeferTest(unittest.TestCase):
    def test_a_green_drift_run_under_30_minutes_ago_defers(self) -> None:
        answer = debounce.defer(NOW, 20, [run(19, 10), run(18, 40)], replayed(18, 19))
        self.assertTrue(answer.yes, answer.why)

    def test_the_drift_run_is_found_past_runs_that_left_the_rows_out(self) -> None:
        self.assertTrue(debounce.defer(NOW, 20, [run(19, 2), run(18, 20)], replayed(18)).yes)
        self.assertFalse(debounce.defer(NOW, 20, [run(19, 2), run(18, 31)], replayed(18)).yes)

    def test_a_drift_run_30_minutes_ago_or_more_replays(self) -> None:
        answer = debounce.defer(NOW, 20, [run(19, 30)], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("ended 30 min ago", answer.why)

    def test_a_red_drift_run_is_never_debounced(self) -> None:
        answer = debounce.defer(NOW, 20, [run(19, 1, "failure")], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("red", answer.why)

    def test_cancelled_running_and_later_runs_are_no_drift_run(self) -> None:
        runs = [run(21, 1), run(19, 1, "cancelled"), run(18, 1, "", "in_progress"), run(17, 50)]
        self.assertFalse(debounce.defer(NOW, 20, runs, replayed(17, 18, 19, 21)).yes)

    def test_no_drift_run_within_the_walk_replays(self) -> None:
        runs = [run(i, 1) for i in range(1, 20)]
        answer = debounce.defer(NOW, 20, runs, replayed(1))  # 18 runs back: past WALK
        self.assertFalse(answer.yes)
        self.assertIn("no drift run", answer.why)

    def test_unreadable_runs_or_jobs_replay(self) -> None:
        self.assertFalse(debounce.defer(NOW, 20, None, replayed(19)).yes)
        self.assertFalse(debounce.defer(NOW, 20, [run(19, 1)], lambda r: None).yes)


class DueTest(unittest.TestCase):
    def test_a_left_out_newest_run_is_covered_once_the_drift_run_is_30_minutes_old(self) -> None:
        self.assertTrue(debounce.due(NOW, [run(20, 5), run(19, 35)], replayed(19)).yes)
        answer = debounce.due(NOW, [run(20, 5), run(19, 25)], replayed(19))
        self.assertFalse(answer.yes)
        self.assertIn("not yet", answer.why)

    def test_a_newest_run_that_replayed_the_rows_is_covered(self) -> None:
        self.assertFalse(debounce.due(NOW, [run(20, 50)], replayed(20)).yes)

    def test_a_queued_or_running_run_covers_main(self) -> None:
        self.assertFalse(debounce.due(NOW, [run(21, 0, "", "queued"), run(20, 50), run(19, 90)], replayed(19)).yes)

    def test_a_red_newest_run_waits_for_its_fix(self) -> None:
        self.assertFalse(debounce.due(NOW, [run(20, 50, "failure"), run(19, 90)], replayed(19)).yes)

    def test_no_drift_run_in_reach_dispatches_but_an_unread_one_waits(self) -> None:
        self.assertTrue(debounce.due(NOW, [run(20, 5)], replayed()).yes)
        self.assertFalse(debounce.due(NOW, [run(20, 5)], lambda r: None).yes)
        self.assertFalse(debounce.due(NOW, None, replayed()).yes)
        self.assertFalse(debounce.due(NOW, [], replayed()).yes)


class FakeForge:
    def __init__(self, runs: Optional[List[Dict[str, Any]]], jobs: Dict[str, List[Dict[str, Any]]]) -> None:
        self._runs, self._jobs = runs, jobs

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        return self._runs

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        return self._jobs.get(run)


class FakeDispatcher:
    def __init__(self, ok: bool = True) -> None:
        self.ok, self.sent = ok, []  # type: bool, List[Any]

    def dispatch(self, workflow: str, ref: str, args: Any = ()) -> bool:
        self.sent.append((workflow, ref))
        return self.ok


def outputs(text: str) -> Dict[str, str]:
    return dict(line.split("=", 1) for line in text.splitlines() if "=" in line)


class CommandsTest(unittest.TestCase):
    def quiet(self, command: Any, *args: Any) -> "tuple[int, str]":
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            code = command(*args)
        return code, out.getvalue()

    def test_a_deferred_preflight_leaves_every_country_out(self) -> None:
        forge = FakeForge([run(19, 5)], {"19": DRIFT_JOBS})
        _code, said = self.quiet(debounce.cmd_preflight, forge, 20, NOW)
        self.assertEqual(("true", ",".join(debounce.drift_skip_gate.CODES)),
                         (outputs(said)["drift-defer"], outputs(said)["drift-skip"]))

    def test_a_preflight_that_replays_leaves_nothing_out(self) -> None:
        forge = FakeForge([run(19, 5)], {"19": TAKES_JOBS})
        _code, said = self.quiet(debounce.cmd_preflight, forge, 20, NOW)
        self.assertEqual(("false", ""), (outputs(said)["drift-defer"], outputs(said)["drift-skip"]))

    def test_the_tail_dispatches_main_only_when_due(self) -> None:
        dispatcher = FakeDispatcher()
        forge = FakeForge([run(20, 5), run(19, 40)], {"20": TAKES_JOBS, "19": DRIFT_JOBS})
        self.assertEqual(0, self.quiet(debounce.cmd_tail, forge, dispatcher, NOW)[0])
        self.assertEqual([("identity-takes.yml", "main")], dispatcher.sent)
        forge._jobs["20"] = DRIFT_JOBS
        self.quiet(debounce.cmd_tail, forge, dispatcher, NOW)
        self.assertEqual(1, len(dispatcher.sent))

    def test_a_refused_dispatch_fails_the_tick(self) -> None:
        forge = FakeForge([run(20, 5)], {"20": TAKES_JOBS})
        self.assertEqual(1, self.quiet(debounce.cmd_tail, forge, FakeDispatcher(ok=False), NOW)[0])


if __name__ == "__main__":
    unittest.main()
