#!/usr/bin/env python3
"""timings_poller.py: the pass's decisions as pure functions (which runs it reports, in what order, how many; a cancelled
run settled unreported; a failure retried, then given up; the checkpoint pruned past the lookback; the lag), the pass
over in-memory state and fakes (idempotent: a second pass reports nothing new; a re-run attempt is new; one run's
exception never ends the pass), and the CLI black-box against a fake gh and a local OTLP receiver."""
from __future__ import annotations

import http.server
import json
import os
import sys
import tempfile
import threading
import unittest
import unittest.mock
from typing import Any, Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import timings_poller as poller  # noqa: E402
from harness import cli_harness  # noqa: E402
from harness.cli_harness import commit_files, scratch_git, scratch_repo  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_state import JsonState  # noqa: E402

NOW = poller.epoch("2026-12-01T12:00:00Z")


def run(run_id: int, completed: str = "2026-12-01T11:00:00Z", conclusion: str = "success", attempt: int = 1,
        created: str = "2026-12-01T10:00:00Z", path: str = ".github/workflows/ios.yml", branch: str = "main") -> Dict[str, Any]:
    return {"id": run_id, "run_attempt": attempt, "conclusion": conclusion, "created_at": created, "updated_at": completed,
            "path": path, "head_branch": branch, "head_sha": "abc%d" % run_id, "workflow_id": 1, "name": "iOS"}


def completed(*records: Dict[str, Any]) -> List[poller.Completed]:
    return [poller.completed_of(record) for record in records]


EMPTY = poller.Checkpoint({}, {})


class CompletedTest(unittest.TestCase):
    def test_a_run_is_keyed_by_its_id_and_attempt(self) -> None:
        self.assertEqual(["7/1", "7/2"], [r.key for r in completed(run(7), run(7, attempt=2))])

    def test_only_a_main_run_on_main_reads_the_quality_series(self) -> None:
        main = ".github/workflows/main.yml"
        self.assertEqual([True, False, False], [r.quality for r in completed(
            run(1, path=main), run(2, path=main, branch="measure/x"), run(3))])


class PlanTest(unittest.TestCase):
    def test_the_oldest_completed_first_bounded_the_rest_waiting(self) -> None:
        runs = completed(run(1, completed="2026-12-01T11:30:00Z"), run(2, completed="2026-12-01T11:10:00Z"),
                         run(3, completed="2026-12-01T11:20:00Z"))
        the_plan = poller.plan(runs, EMPTY, 2)
        self.assertEqual((["2/1", "3/1"], ["1/1"]), ([r.key for r in the_plan.report], [r.key for r in the_plan.waiting]))

    def test_a_cancelled_run_is_skipped_and_takes_no_slot(self) -> None:
        the_plan = poller.plan(completed(run(1, conclusion="cancelled"), run(2)), EMPTY, 1)
        self.assertEqual((["2/1"], ["1/1"], []), ([r.key for r in the_plan.report], [r.key for r in the_plan.skipped],
                                                  list(the_plan.waiting)))

    def test_a_settled_run_is_not_planned_again_but_its_rerun_is(self) -> None:
        checkpoint = poller.Checkpoint({"1/1": NOW}, {})
        the_plan = poller.plan(completed(run(1), run(1, attempt=2)), checkpoint, 10)
        self.assertEqual(["1/2"], [r.key for r in the_plan.report])


class SettledTest(unittest.TestCase):
    def test_reported_and_skipped_runs_are_settled_at_their_creation(self) -> None:
        the_plan = poller.plan(completed(run(1), run(2, conclusion="cancelled")), EMPTY, 10)
        after = poller.settled(EMPTY, the_plan, {}, NOW)
        self.assertEqual(({"1/1": NOW - 7200, "2/1": NOW - 7200}, {}), (after.done, after.tries))

    def test_a_failure_is_retried_then_given_up(self) -> None:
        the_plan = poller.plan(completed(run(1)), EMPTY, 10)
        checkpoint = EMPTY
        for expected in ({"1/1": 1}, {"1/1": 2}):
            checkpoint = poller.settled(checkpoint, the_plan, {"1/1": "HTTP 500"}, NOW)
            self.assertEqual((expected, {}), (checkpoint.tries, checkpoint.done))
        checkpoint = poller.settled(checkpoint, the_plan, {"1/1": "HTTP 500"}, NOW)
        self.assertEqual(({}, ["1/1"]), (checkpoint.tries, list(checkpoint.done)))

    def test_a_retry_that_succeeds_forgets_its_tries(self) -> None:
        the_plan = poller.plan(completed(run(1)), EMPTY, 10)
        after = poller.settled(poller.Checkpoint({}, {"1/1": 2}), the_plan, {}, NOW)
        self.assertEqual(({}, ["1/1"]), (after.tries, list(after.done)))

    def test_a_run_created_before_the_lookback_is_dropped(self) -> None:
        old = NOW - poller.LOOKBACK_SECONDS - 1
        after = poller.settled(poller.Checkpoint({"9/1": old, "8/1": NOW - 60}, {}), poller.Plan((), (), ()), {}, NOW)
        self.assertEqual({"8/1": NOW - 60}, after.done)


class LagAndHealthTest(unittest.TestCase):
    def test_the_lag_is_the_oldest_unreported_completed_run(self) -> None:
        the_plan = poller.plan(completed(run(1, completed="2026-12-01T11:50:00Z"), run(2, completed="2026-12-01T11:40:00Z"),
                                         run(3, completed="2026-12-01T11:55:00Z")), EMPTY, 2)
        self.assertEqual(300.0, poller.lag(the_plan, {}, NOW))  # 3 waits; 1 and 2 reported
        self.assertEqual(1200.0, poller.lag(the_plan, {"2/1": "x"}, NOW))
        self.assertEqual(0.0, poller.lag(poller.Plan((), (), ()), {}, NOW))

    def test_the_health_gauges_count_each_outcome(self) -> None:
        the_plan = poller.plan(completed(run(1), run(2), run(3, conclusion="cancelled"), run(4)), EMPTY, 2)
        metrics = poller.health(the_plan, {"2/1": "x"}, NOW)["resourceMetrics"][0]["scopeMetrics"][0]["metrics"]
        runs = {p["attributes"][0]["value"]["stringValue"]: p["asDouble"]
                for m in metrics if m["name"] == "kinowo_timings_poller_runs" for p in m["gauge"]["dataPoints"]}
        self.assertEqual({"reported": 1.0, "failed": 1.0, "skipped": 1.0, "waiting": 1.0}, runs)
        self.assertEqual(["kinowo_timings_poller_last_pass_timestamp_seconds", "kinowo_timings_poller_lag_seconds",
                          "kinowo_timings_poller_runs"], [m["name"] for m in metrics])


class FakeRuns:
    def __init__(self, records: List[Dict[str, Any]]) -> None:
        self.records = records
        self.asked: List[str] = []

    def completed_runs(self, created_since: str) -> List[Dict[str, Any]]:
        self.asked.append(created_since)
        return self.records


class FakeReporter:
    def __init__(self, failing: Optional[Dict[str, Any]] = None) -> None:
        self.reported: List[str] = []
        self.failing = failing or {}

    def report(self, run: poller.Completed) -> Optional[str]:
        self.reported.append(run.key)
        outcome = self.failing.get(run.key)
        if isinstance(outcome, Exception):
            raise outcome
        return outcome


class PollTest(unittest.TestCase):
    def setUp(self) -> None:
        self.state = JsonState(Files.in_memory(), "/state/checkpoint.json")
        self.pushed: List[Any] = []

    def pusher(self, payload: Any) -> Optional[str]:
        self.pushed.append(payload)
        return None

    def test_a_second_pass_reports_nothing_new(self) -> None:
        runs, reporter = FakeRuns([run(1), run(2, conclusion="cancelled")]), FakeReporter()
        poller.poll(runs, reporter, self.state, self.pusher, NOW, 10)
        lines = poller.poll(runs, reporter, self.state, self.pusher, NOW + 120, 10)
        self.assertEqual(["1/1"], reporter.reported)
        self.assertEqual(["2026-11-30T12:00:00Z", "2026-11-30T12:02:00Z"], runs.asked)
        self.assertEqual(["ci-timings-poller: reported=0 failed=0 skipped=0 waiting=0 lag=0s"], lines)
        self.assertEqual(2, len(self.pushed))  # the health gauges, each pass

    def test_one_runs_exception_is_its_failure_and_the_pass_goes_on(self) -> None:
        reporter = FakeReporter({"1/1": RuntimeError("gh: HTTP 502")})
        lines = poller.poll(FakeRuns([run(1), run(2)]), reporter, self.state, self.pusher, NOW, 10)
        self.assertEqual(["1/1", "2/1"], reporter.reported)
        self.assertEqual("ci-timings-poller: run 1/1 not reported: RuntimeError: gh: HTTP 502", lines[0])
        self.assertEqual({"done": {"2/1": NOW - 7200}, "tries": {"1/1": 1}}, self.state.load())

    def test_the_bound_leaves_the_rest_to_the_next_pass(self) -> None:
        runs, reporter = FakeRuns([run(n, completed="2026-12-01T11:0%d:00Z" % n) for n in range(1, 6)]), FakeReporter()
        poller.poll(runs, reporter, self.state, self.pusher, NOW, 2)
        poller.poll(runs, reporter, self.state, self.pusher, NOW, 2)
        self.assertEqual(["1/1", "2/1", "3/1", "4/1"], reporter.reported)


class ClonesTest(unittest.TestCase):
    """A cold clone reads a revision's quality series with no lazy fetch: what it reads came in one request (a lazy
    fetch a blob, 1400 connections, failed a cold read on one refused connection, 2026-12-02)."""

    def test_only_the_read_roots_blobs_are_wanted(self) -> None:
        listing = "".join("100644 blob %s\t%s\n" % (oid, path) for oid, path in (
            ("a1", "test/resources/py-quality-baseline.tsv"), ("a2", "test/resources/fixtures/big.json"),
            ("a3", "scripts/tool.py"), ("a4", "web/app.js"))) + "040000 tree t1\tscripts\n"
        self.assertEqual(["a1", "a3"], poller.wanted_blobs(listing, poller.MOVIES_READS))

    def test_a_cold_clone_reads_the_quality_series_without_a_lazy_fetch(self) -> None:
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        origins = {}
        # agentctl first: the payload reads agentctl at its last commit at or before the movies commit's second, so an
        # agentctl commit made after it -- one second later when the two straddle a second -- would not be read at all.
        for name, files in (("agentctl", {"quality/types-baseline.tsv": "mypy-errors\talpha\t20\n"}),
                            ("movies", {"test/resources/py-quality-baseline.tsv": "cognitive\tscripts/a.py:f\t14\n",
                                        "test/resources/fixtures/big.json": "{}\n", "scripts/a.py": "print(1)\n"})):
            origin = scratch_repo(os.path.join(work.name, name))
            commit_files(origin, files, "baselines")
            scratch_git(origin, "config", "uploadpack.allowFilter", "true")
            scratch_git(origin, "config", "uploadpack.allowAnySHA1InWant", "true")
            origins[name] = origin
        sha = scratch_git(origins["movies"], "rev-parse", "HEAD").strip()
        state = os.path.join(work.name, "state")
        os.makedirs(state)
        clones = poller.Clones(state, "file://" + origins["movies"], "file://" + origins["agentctl"])
        movies, agentctl = clones.at(sha)
        with unittest.mock.patch.dict(os.environ, {"GIT_NO_LAZY_FETCH": "1"}):
            document = poller.quality_metrics.revision_payload(movies, sha, agentctl, "main")
        points = document["resourceMetrics"][0]["scopeMetrics"][0]["metrics"][0]["gauge"]["dataPoints"]
        self.assertTrue(any(p["asDouble"] == 1.0 and {"key": "repo", "value": {"stringValue": "agentctl"}} in p["attributes"]
                            for p in points))


# ---------------------------------------------------------------- the CLI, black-box

GH = r"""
import datetime, json
def at(seconds):
    now = datetime.datetime.now(datetime.timezone.utc)
    return (now - datetime.timedelta(seconds=seconds)).strftime("%Y-%m-%dT%H:%M:%SZ")
path = [a for a in argv if a.startswith("repos/")][0]
run = {"id": 11, "run_attempt": 1, "conclusion": "success", "status": "completed", "workflow_id": 5, "name": "iOS",
       "path": ".github/workflows/none.yml", "head_branch": "measure/x", "head_sha": "abc", "run_number": 3,
       "event": "push", "created_at": at(600), "updated_at": at(60), "run_started_at": at(600)}
cancelled = dict(run, id=12, conclusion="cancelled")
job = {"id": 21, "name": "build", "status": "completed", "conclusion": "success", "created_at": at(590),
       "started_at": at(580), "completed_at": at(100), "labels": ["ubuntu-26.04"], "runner_name": "GitHub Actions 1",
       "steps": [{"name": "Compile", "started_at": at(570), "completed_at": at(200), "conclusion": "success"}]}
if "/actions/runs?status=completed" in path:
    out(json.dumps({"workflow_runs": [run, cancelled]}))
elif path.endswith("/actions/workflows/5"):
    out(json.dumps({"name": "iOS"}))
elif "/runs/11/jobs" in path:
    out(json.dumps({"jobs": [job]}))
elif "/actions/runs?branch=" in path:
    out(json.dumps({"workflow_runs": []}))
elif path.endswith("/contents/.github/workflows/none.yml?ref=abc"):
    err("gh: Not Found (HTTP 404)")
    exit(1)
else:
    err("no such fake answer: " + path)
    exit(1)
"""


class Receiver(http.server.BaseHTTPRequestHandler):
    received: List[Any] = []

    def do_POST(self) -> None:
        Receiver.received.append((self.path, json.loads(self.rfile.read(int(self.headers["Content-Length"])))))
        self.send_response(200)
        self.end_headers()

    def log_message(self, *args: Any) -> None:
        return None


class CliTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/ci/timings_poller.py")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("gh", GH)
        Receiver.received = []
        self.server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Receiver)
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.server.shutdown)
        os.makedirs(self.path("state"))

    def poll(self) -> Any:
        endpoint = "http://127.0.0.1:%d/api/v1/otlp/v1/metrics" % self.server.server_address[1]
        return self.run_tool("--repo", "o/r", "--state", self.path("state"), "--otlp-endpoint", endpoint,
                             env={"GH_TOKEN": None, "CI_TIMINGS_CACHE": self.path("cache")})

    def names(self) -> List[str]:
        return [m["name"] for _, body in Receiver.received for rm in body["resourceMetrics"]
                for sm in rm["scopeMetrics"] for m in sm["metrics"]]

    def test_a_completed_run_is_pushed_once_and_a_cancelled_one_never(self) -> None:
        first = self.poll()
        self.assertEqual(0, first.code, first.output)
        self.assertIn("ci-timings-poller: reported=1 failed=0 skipped=1 waiting=0 lag=0s", first.stdout)
        self.assertEqual({"/api/v1/otlp/v1/metrics"}, {path for path, _ in Receiver.received})
        self.assertEqual(1, self.names().count("kinowo_ci_job_seconds"))
        self.assertIn("kinowo_timings_poller_lag_seconds", self.names())
        second = self.poll()
        self.assertIn("ci-timings-poller: reported=0 failed=0 skipped=0 waiting=0 lag=0s", second.stdout)
        self.assertEqual(1, self.names().count("kinowo_ci_job_seconds"))
        self.assertEqual(["11/1", "12/1"], sorted(json.loads(self.read("state/checkpoint.json"))["done"]))

    def test_a_failed_listing_is_said_and_never_an_error(self) -> None:
        self.fakes.program("gh", "err('HTTP 502'); exit(1)")
        done = self.poll()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("ci-timings-poller: pass failed: CalledProcessError", done.stdout)


class LinesTest(unittest.TestCase):
    def test_each_blob_is_a_line(self) -> None:
        self.assertEqual("a\nb\n", poller.lines_of(["a", "b"]))
        self.assertEqual("", poller.lines_of([]))


if __name__ == "__main__":
    unittest.main()
