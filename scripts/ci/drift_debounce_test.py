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
              {"name": "leg (poland) / takes-drift (poland)", "conclusion": "success",
               "steps": [{"name": "Check that the incremental state ends where a whole resolve does (seed group 1)"}]}]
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
        self.assertTrue(debounce.ran_drift([{"name": "takes-drift (spain)", "conclusion": "failure"}]))

    def test_takes_rows_alone_or_a_skipped_drift_row_are_none(self) -> None:
        self.assertFalse(debounce.ran_drift(TAKES_JOBS))
        self.assertFalse(debounce.ran_drift([{"name": "leg (poland) / takes-drift (poland)", "conclusion": "skipped"}]))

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
        self.read: List[str] = []

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        return self._runs

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        self.read.append(run)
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

    def test_a_preflight_that_replays_hands_each_country_its_next_group(self) -> None:
        forge = FakeForge([run(19, 45), run(18, 90)], {"19": DRIFT_JOBS, "18": TAKES_JOBS})
        _code, said = self.quiet(debounce.cmd_preflight, forge, 20, NOW)
        self.assertEqual("pl:2,uk:all,de:all,us:all,es:all", outputs(said)["drift-groups"])
        self.assertEqual(["19", "18"], forge.read, "each run's jobs read once")

    def test_a_deferred_preflight_names_no_group(self) -> None:
        _code, said = self.quiet(debounce.cmd_preflight, FakeForge([run(19, 5)], {"19": DRIFT_JOBS}), 20, NOW)
        self.assertEqual("", outputs(said)["drift-groups"])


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


def drift_row(country: str, group: str, conclusion: str = "success") -> Dict[str, Any]:
    return {"name": f"leg ({country}) / takes-drift ({country})", "conclusion": conclusion,
            "steps": [{"name": "Set up job"}, {"name": f"Check that ... does (seed group {group})"}]}


class RotationTest(unittest.TestCase):
    """THE ROTATION: each country turns from the group its newest decided drift row replayed."""

    def groups(self, runs: List[Dict[str, Any]], jobs: Dict[str, Optional[List[Dict[str, Any]]]]) -> Dict[str, str]:
        return debounce.drift_groups(runs, lambda r: jobs.get(str(r["databaseId"]), []))

    def test_each_country_turns_from_its_own_newest_row(self) -> None:
        got = self.groups([run(9, 10), run(8, 60)],
                          {"9": [drift_row("poland", "1"), drift_row("germany", "2", "failure")],
                           "8": [drift_row("poland", "2"), drift_row("spain", "all"), drift_row("united-states", "2"),
                                 drift_row("germany", "1")]})
        self.assertEqual({"pl": "2", "de": "2", "uk": "all", "es": "1", "us": "1"}, got)

    def test_every_seed_is_covered_within_k_drift_runs(self) -> None:
        runs: List[Dict[str, Any]] = []
        jobs: Dict[str, Optional[List[Dict[str, Any]]]] = {}
        k = debounce.drift_seeds.GROUPS
        replayed: Dict[str, List[str]] = {code: [] for code in debounce.drift_skip_gate.CODES}
        for number in range(1, 3 * k + 2):  # green drift runs, each preflight reading the ones before it
            groups = self.groups(runs, jobs)
            for code, group in groups.items():
                replayed[code].append(group)
            jobs[str(number)] = [drift_row(debounce.drift_skip_gate.COUNTRY[c], g) for c, g in groups.items()]
            runs.insert(0, run(number, 0))
        every = {str(g) for g in range(1, k + 1)}
        for code, groups in replayed.items():
            self.assertEqual("all", groups[0], "the first run reads no group: every group")
            for start in range(1, len(groups) - k + 1):  # ANY k runs in a row replay every group
                self.assertEqual(every, set(groups[start:start + k]), f"{code} runs {start}..{start + k - 1}: {groups}")

    def test_a_red_group_repeats_and_an_unnamed_or_skipped_row_is_no_group(self) -> None:
        got = self.groups([run(9, 10)], {"9": [drift_row("poland", "2", "failure"),
                                               {"name": "takes-drift (germany)", "conclusion": "success", "steps": []},
                                               drift_row("spain", "1", "skipped")]})
        self.assertEqual(("2", "all", "all"), (got["pl"], got["de"], got["es"]))

    def test_an_unread_job_list_ends_the_walk_every_group_after_it(self) -> None:
        got = self.groups([run(9, 10), run(8, 60)], {"9": None, "8": [drift_row("poland", "1")]})
        self.assertEqual("all", got["pl"])


if __name__ == "__main__":
    unittest.main()
