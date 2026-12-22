"""Prometheus's HTTP API for the alert backtest (infra/bin/backtest-alerts): `curl` for the transport, because only
curl speaks SOCKS without a dependency, and the range fetch that halves a query that timed out."""

from __future__ import annotations

import json
import os
import sys
import urllib.parse
from dataclasses import dataclass
from typing import Any, Callable, Dict, Iterable, List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from seams.tool_clock import Clock  # noqa: E402
from tool_process import Captured, Command, Runner  # noqa: E402


class QueryTimeout(RuntimeError):
    """Prometheus could not evaluate a query inside its query timeout (or curl gave up waiting)."""


_TIMEOUT_MARKERS = ("query timed out", "context deadline exceeded", "curl: (28)")
ATTEMPTS = 3
# How long curl waits for an answer: past the replay's own --query.timeout=10m (backtest_replay.replay_arguments), so a
# query is cut by Prometheus saying so, never by curl at 180 s while Prometheus goes on evaluating it -- which under a
# busy runner turned every slow day into a halved retry of work already half done.
REQUEST_SECONDS = 660
_PERMANENT_MARKERS = ("exceeded maximum resolution", "parse error")


def is_query_timeout(message: str) -> bool:
    """Whether an error says the query ran out of time -- which a SMALLER range can fix -- rather
    than being wrong (a parse error) or the path to Prometheus failing (a proxy drop), which it cannot."""
    return any(m in message for m in _TIMEOUT_MARKERS)


def fetch_range(get_chunk: Callable[[float, float], Sequence[Mapping[str, Any]]], start: float, end: float, step: float,
                chunk: float = 86400, min_chunk: float = 3600) -> Dict[str, Set[float]]:
    """{series key: set(timestamps)} over [start, end] on a `step` grid, asking `get_chunk(t0, t1)`
    for `chunk`-second ranges. A range that times out is HALVED (on the step grid) and both halves
    asked, down to `min_chunk`: a heavy rule over a day can exceed Prometheus's query timeout where
    the same rule over six hours does not, and retrying the day whole only times out again. A range
    still timing out at the floor raises QueryTimeout."""
    series: Dict[str, Set[float]] = {}

    def fetch(t0: float, t1: float) -> None:
        try:
            results = get_chunk(t0, t1)
        except QueryTimeout:
            if t1 - t0 < 2 * min_chunk:
                raise
            mid = t0 + ((t1 - t0) // 2 // step) * step
            fetch(t0, mid)
            fetch(mid + step, t1)
            return
        for result in results:
            key = json.dumps(result["metric"], sort_keys=True)
            series.setdefault(key, set()).update(float(v[0]) for v in result["values"])

    for t0, t1 in chunk_ranges(start, end, step, chunk):
        fetch(t0, t1)
    return series


def chunk_ranges(start: float, end: float, step: float, chunk: float = 86400) -> List[Tuple[float, float]]:
    """[start, end] cut into `chunk`-second ranges on the `step` grid, each as the (first, last) timestamp asked for."""
    ranges: List[Tuple[float, float]] = []
    t = start
    while t <= end:
        chunk_end = min(t + chunk - step, end)
        ranges.append((t, chunk_end))
        t = chunk_end + step
    return ranges


def merged_series(parts: Iterable[Mapping[str, Set[float]]]) -> Dict[str, Set[float]]:
    """The series of several ranges of one query as one: a series' timestamps are the union over the ranges."""
    merged: Dict[str, Set[float]] = {}
    for part in parts:
        for key, stamps in part.items():
            merged.setdefault(key, set()).update(stamps)
    return merged


def _json_body(stdout: str) -> Mapping[str, Any]:
    body: Any
    try:
        body = json.loads(stdout)
    except ValueError:
        body = None
    return body if isinstance(body, dict) else {"status": "error", "error": stdout[:200]}


def reply_of(returncode: int, stdout: str, stderr: str) -> Tuple[Any, Optional[str]]:
    """(data, None) for a successful reply, (None, the error) for one worth asking again; a reply that fails the
    same way every time (a parse error, a range past the maximum resolution) raises RuntimeError."""
    if returncode != 0:
        return None, stderr.strip()[:200]
    body = _json_body(stdout)
    if body.get("status") == "success":
        return body["data"], None
    error = str(body.get("error", "unknown error"))
    if any(marker in error for marker in _PERMANENT_MARKERS):
        raise RuntimeError(error)
    return None, error


@dataclass(frozen=True)
class Step(object):
    """What one curl attempt decided: the data, an error to ask again after `wait` seconds, or an error that ends the
    asking (a query timeout, which a smaller range fixes, or a reply that fails the same way every time)."""
    data: Any = None
    error: str = ""
    wait: float = 0
    done: bool = False
    timed_out: bool = False

    def finish(self) -> Any:
        """The answer of a step that is done; the error it ended on otherwise."""
        if self.timed_out:
            raise QueryTimeout(self.error)
        return self.data


def judged(attempt: int, answer: Captured) -> Step:
    """The step a curl answer is, on the `attempt`th (from 0): a timeout fails the same way again at the same size, so
    the caller splits the range instead of asking again; anything else is asked again after a growing wait."""
    data, failure = reply_of(answer.code, answer.stdout, answer.stderr)
    if failure is None:
        return Step(data=data, done=True)
    if is_query_timeout(failure):
        return Step(error=failure, done=True, timed_out=True)
    return Step(error=failure, wait=2 * (attempt + 1))


def alert_names(rules: Any) -> Set[str]:
    """The names of the alerting rules of a /api/v1/rules answer."""
    return {r["name"] for g in rules["groups"] for r in g["rules"]}


def recording_queries(rules: Any) -> Dict[str, str]:
    """{record: its query} of the recording rules of a /api/v1/rules answer."""
    return {r["name"]: r["query"] for g in rules["groups"] for r in g["rules"]}


def get_command(url: str, socks: Optional[str], params: Mapping[str, Any], timeout: float) -> List[str]:
    command = ["curl", "-sS", "-G", "--max-time", str(timeout), "--data", urllib.parse.urlencode(params, doseq=True)]
    if socks:
        command += ["--socks5-hostname", socks]
    return command + [url]


def ready_command(url: str, socks: Optional[str]) -> List[str]:
    command = ["curl", "-s", "--max-time", "5", url + "/-/ready"]
    if socks:
        command[1:1] = ["--socks5-hostname", socks]
    return command


class Prometheus(object):
    """Prometheus's HTTP API over curl, run by the injected `runner` under the environment `env` (as the tool's own
    process had it: a proxy variable curl honours), the retry waits taken on the injected `clock`."""

    def __init__(self, url: str, socks: Optional[str], clock: Clock, runner: Runner, env: Mapping[str, str]) -> None:
        self.url, self.socks, self.clock, self.runner, self.env = url.rstrip("/"), socks, clock, runner, env

    def curl(self, argv: Sequence[str]) -> Captured:
        return self.runner.capture(Command(argv, self.env))

    def get(self, path: str, params: Mapping[str, Any], timeout: float = REQUEST_SECONDS) -> Any:
        return self._asked(get_command(self.url + path, self.socks, params, timeout), 0)

    def _asked(self, command: Sequence[str], attempt: int) -> Any:
        """The answer, asking again (up to three times in all, after a growing wait) while `judged` says to."""
        step = judged(attempt, self.curl(command))
        if step.done:
            return step.finish()
        self.clock.sleep(step.wait)
        if attempt == ATTEMPTS - 1:
            raise RuntimeError(step.error)
        return self._asked(command, attempt + 1)

    def ready(self) -> bool:
        return self.curl(ready_command(self.url, self.socks)).code == 0

    def metric_names(self, start: float, end: float) -> Set[str]:
        return set(self.get("/api/v1/label/__name__/values", {"start": start, "end": end}))

    def loaded_alerts(self) -> Set[str]:
        return alert_names(self.get("/api/v1/rules", {"type": "alert"}))

    def loaded_recordings(self) -> Dict[str, str]:
        return recording_queries(self.get("/api/v1/rules", {"type": "record"}))

    def format_query(self, expr: str) -> str:
        return str(self.get("/api/v1/format_query", {"query": expr}))

    def lowest_timestamp(self) -> Optional[float]:
        data = self.get("/api/v1/query", {"query": "min(prometheus_tsdb_lowest_timestamp_seconds)"})
        return float(data["result"][0]["value"][1]) if data["result"] else None

    def presence(self, expr: str, start: float, end: float, step: float, chunk: float = 86400) -> Dict[str, Set[float]]:
        """{series key: set(timestamps)} for `expr` over [start, end] on a `step` grid."""
        def get_chunk(t0: float, t1: float) -> Sequence[Mapping[str, Any]]:
            return self.get("/api/v1/query_range", {"query": expr, "start": t0, "end": t1, "step": step})["result"]
        return fetch_range(get_chunk, start, end, step, chunk=chunk, min_chunk=min(3600, chunk))

    def presence_of_range(self, expr: str, first: float, last: float, step: float) -> Dict[str, Set[float]]:
        """`presence` over one range of `chunk_ranges`: a task of its own for a pool (one query, halved on a timeout)."""
        return self.presence(expr, first, last, step, chunk=last - first + step)
