#!/usr/bin/env python3
"""scripts/ci/convergence_debounce.py: which jobs are a convergence leg, the preflight's outputs and the tail over a fake
forge and dispatcher (the rule they apply, defer and due: run_debounce_test.py).
Run: python3 scripts/ci/convergence_debounce_test.py"""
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
import convergence_debounce as debounce  # noqa: E402
import run_debounce  # noqa: E402

NOW = datetime(2026, 12, 6, 12, 0, tzinfo=timezone.utc).timestamp()
LEG_JOBS = [{"name": "preflight", "conclusion": "success"},
            {"name": "leg (poland) / convergence (poland)", "conclusion": "success"},
            {"name": "leg (poland) / order-independence-p01-pass0 (poland)", "conclusion": "success"},
            {"name": "order-independence-p01 (poland)", "conclusion": "success"}]
LEFT_OUT_JOBS = [{"name": "preflight", "conclusion": "success"}, {"name": "leg", "conclusion": "skipped"},
                 {"name": "request-bisect", "conclusion": "skipped"}]


def run(run_id: int, minutes_ago: float, conclusion: str = "success", status: str = "completed") -> Dict[str, Any]:
    ended = datetime.fromtimestamp(NOW - minutes_ago * 60, tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    return {"databaseId": run_id, "headSha": f"{run_id:040d}", "status": status, "conclusion": conclusion, "updatedAt": ended}


class RanLegsTest(unittest.TestCase):
    def test_a_full_leg_run_to_a_verdict_is_a_leg_run(self) -> None:
        self.assertIs(run_debounce.Coverage.RAN, debounce.ran_legs(LEG_JOBS))
        self.assertIs(run_debounce.Coverage.RAN,
                      debounce.ran_legs([{"name": "leg (spain) / convergence (spain)", "conclusion": "failure"}]))

    def test_a_skipped_leg_job_or_order_rows_alone_are_no_leg_run(self) -> None:
        self.assertIs(run_debounce.Coverage.LEFT_OUT, debounce.ran_legs(LEFT_OUT_JOBS))
        self.assertIs(run_debounce.Coverage.LEFT_OUT, debounce.ran_legs(LEG_JOBS[2:]))

    def test_an_unread_job_list_is_unread(self) -> None:
        self.assertIs(run_debounce.Coverage.UNREAD, debounce.ran_legs(None))


class FakeForge:
    def __init__(self, runs: Optional[List[Dict[str, Any]]], jobs: Dict[str, List[Dict[str, Any]]]) -> None:
        self._runs, self._jobs, self.workflow = runs, jobs, debounce.WORKFLOW

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        return self._runs

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        return self._jobs.get(run)


class FakeDispatcher:
    def __init__(self) -> None:
        self.sent: List[Any] = []

    def dispatch(self, workflow: str, ref: str, args: Any = ()) -> bool:
        self.sent.append((workflow, ref))
        return True


def quiet(command: Any, *args: Any) -> "tuple[int, Dict[str, str]]":
    out = io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
        code = command(*args)
    return code, dict(line.split("=", 1) for line in out.getvalue().splitlines() if "=" in line)


class CommandsTest(unittest.TestCase):
    def test_a_run_within_30_minutes_of_a_green_leg_run_is_debounced(self) -> None:
        forge = FakeForge([run(19, 5), run(18, 20)], {"19": LEFT_OUT_JOBS, "18": LEG_JOBS})
        _code, said = quiet(debounce.cmd_preflight, forge, 20, NOW)
        self.assertEqual("true", said["debounced"], said["debounce-why"])

    def test_a_run_after_a_red_or_an_old_leg_run_runs_the_legs(self) -> None:
        for runs in ([run(19, 5, "failure")], [run(19, 31)]):
            _code, said = quiet(debounce.cmd_preflight, FakeForge(runs, {"19": LEG_JOBS}), 20, NOW)
            self.assertEqual("false", said["debounced"], said["debounce-why"])

    def test_the_tail_dispatches_the_suite_on_main_once_the_legs_are_due(self) -> None:
        dispatcher = FakeDispatcher()
        forge = FakeForge([run(20, 5), run(19, 40)], {"20": LEFT_OUT_JOBS, "19": LEG_JOBS})
        self.assertEqual(0, quiet(run_debounce.cmd_tail, debounce.RULE, forge, debounce.ran_legs, dispatcher, NOW)[0])
        self.assertEqual([("identity-model-convergence.yml", "main")], dispatcher.sent)
        forge._jobs["20"] = LEG_JOBS
        quiet(run_debounce.cmd_tail, debounce.RULE, forge, debounce.ran_legs, dispatcher, NOW)
        self.assertEqual(1, len(dispatcher.sent), "a newest run that ran the legs covers main")


if __name__ == "__main__":
    unittest.main()
