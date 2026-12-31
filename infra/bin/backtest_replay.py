"""WHERE the alert backtest's history comes from (infra/bin/backtest-alerts): production's own Prometheus (`LiveSource`),
or a pulled copy of its blocks (`Snapshot`) that a throwaway Prometheus of the version production runs (`Replay`) is
started over, queried and torn down."""

from __future__ import annotations

import json
import os
import pathlib
import signal
import subprocess
import sys
from types import FrameType, TracebackType
from typing import Any, Callable, Dict, List, Literal, Mapping, Optional, Set, Type

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "scripts" / "lib"))
from processes import machine  # noqa: E402
from mongo.port_probe import free_port  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_clock import Clock  # noqa: E402
from backtest_prometheus import Prometheus
from backtest_series import History, block_spans, holes


def loaded_rules(document: Mapping[str, Any], kind: str) -> Dict[str, str]:
    """{name: query} of the `kind` ("alerting" / "recording") rules in a /api/v1/rules document."""
    return {r["name"]: r["query"] for g in document["data"]["groups"] for r in g["rules"]
            if r.get("type") == kind}


class LiveSource(object):
    """Production's Prometheus itself: what it has loaded now, its retention floor, the window to `now` (the one
    reading of the clock the run takes)."""

    def __init__(self, prom: Prometheus, now: float) -> None:
        self.prom, self.now = prom, now

    def loaded_alerts(self) -> Set[str]:
        return self.prom.loaded_alerts()

    def loaded_recordings(self) -> Dict[str, str]:
        return self.prom.loaded_recordings()

    def history(self) -> History:
        return History(self.prom.lowest_timestamp())

    def latest(self) -> float:
        return self.now


def read_json(files: Files, path: str) -> Any:
    return json.loads(files.read_text(path))


class Snapshot(object):
    """A pulled copy of production's blocks (DIR/tsdb/<ulid>/), with what production had loaded
    (rules.json, buildinfo.json) and the range its blocks cover (pull.json), all captured with it."""

    def __init__(self, directory: str, files: Files) -> None:
        self.files = files
        self.directory = os.path.realpath(directory)
        self.tsdb = os.path.join(self.directory, "tsdb")
        self.pull = read_json(files, os.path.join(self.directory, "pull.json"))
        self.rules = read_json(files, os.path.join(self.directory, "rules.json"))
        self.buildinfo = read_json(files, os.path.join(self.directory, "buildinfo.json"))
        self.version: str = self.buildinfo["data"]["version"]

    def loaded_alerts(self) -> Set[str]:
        """The alerts production had loaded when these blocks END, not at the pull: a day of deploys lies between them,
        and an alert newer than every sample here has nothing to be judged on (Alert backtest #163: three alerts over
        metrics MongoDB 9.0 brought, "dead" or firing 100% over a copy ending before the upgrade). Read off the
        earliest kept generation pulled since that end; this one's own rules when no older one was."""
        return set(loaded_rules(self._rules_at_the_end(), "alerting"))

    def _rules_at_the_end(self) -> Mapping[str, Any]:
        beside = os.path.dirname(self.directory)
        if os.path.basename(beside) != "generations":
            return self.rules
        pulls = {name: read_json(self.files, os.path.join(beside, name, "pull.json"))["pulled_at"]
                 for name in self.files.list(beside) if self.files.exists(os.path.join(beside, name, "pull.json"))}
        since = {pulled_at: name for name, pulled_at in pulls.items() if pulled_at >= self.latest()}
        return read_json(self.files, os.path.join(beside, since[min(since)], "rules.json")) if since else self.rules

    def loaded_recordings(self) -> Dict[str, str]:
        return loaded_rules(self.rules, "recording")

    def history(self) -> History:
        return History(float(self.pull["min_time"]), holes(block_spans(self._metas())))

    def _metas(self) -> List[Mapping[str, Any]]:
        return [read_json(self.files, os.path.join(self.tsdb, ulid, "meta.json")) for ulid in self.pull["blocks"]]

    def latest(self) -> float:
        return float(self.pull["max_time"])


def replay_arguments(binary: str, config: str, data: str, port: int, jobs: int) -> List[str]:
    """The throwaway Prometheus's command line. No scrape targets and no rules (`config` is empty), so
    nothing is written but its own lock and WAL; compaction off (min = max block duration), so the
    copied blocks are never rewritten; retention far past any block, so none is deleted; a query
    timeout long enough that a heavy rule over a day finishes rather than being split."""
    return [binary,
            "--config.file=" + config,
            "--storage.tsdb.path=" + data,
            "--storage.tsdb.retention.time=3650d",
            "--storage.tsdb.min-block-duration=2h",
            "--storage.tsdb.max-block-duration=2h",
            "--web.listen-address=127.0.0.1:%d" % port,
            "--query.timeout=10m",
            "--query.max-concurrency=%d" % max(jobs, 4),
            "--query.max-samples=500000000",
            "--log.level=warn"]


def _clone(source: str, target: str, files: Files) -> bool:
    """A copy-on-write clone (`cp -c`, APFS clonefile); a failed one leaves nothing at `target`."""
    cloned = machine.status(["cp", "-c", "-R", "-L", source, target], out=machine.QUIET, err=machine.QUIET) == 0
    return cloned or _discard(target, files)


def _discard(target: str, files: Files) -> bool:
    files.remove_tree(target)
    return False


_CLONERS: Dict[str, Callable[[str, str, Files], bool]] = {"darwin": _clone}


def private_copy(source: str, target: str, files: Files, platform: str = sys.platform) -> None:
    """`source` copied to `target` for the replay's Prometheus to own, following symlinks (infra/bin/backtest-alerts-local
    links its cached blocks in). On macOS a copy-on-write clone (`cp -c`, APFS clonefile): two weeks of blocks cost
    no time and no space, and the replay's writes land in the clone, never in the cache. Elsewhere, or when the clone
    fails (another volume), a plain copy, as CI's run has always taken."""
    clone = _CLONERS.get(platform)
    if clone is None or not clone(source, target, files):
        _copy(source, target)


def _copy(source: str, target: str) -> None:
    """A plain copy, links followed (`cp -R -L`, as shutil.copytree's default did): Files.copy_tree keeps a link a link,
    which would hand the replay the cache's own blocks."""
    if machine.status(["cp", "-R", "-L", source, target]) != 0:
        raise OSError("cp -R -L %s %s failed" % (source, target))


def _write_empty_config(path: str, files: Files) -> None:
    files.write_text(path, "global: {}\n")


def _tail(path: str, files: Files) -> str:
    return files.read_text(path)[-2000:]


def _stop(process: "subprocess.Popen[bytes]") -> None:
    process.terminate()
    try:
        process.wait(60)
    except subprocess.TimeoutExpired:
        process.kill()
        process.wait()


def _stop_if_running(process: Optional["subprocess.Popen[bytes]"]) -> None:
    if process is not None and process.poll() is None:
        _stop(process)


class ended_by_signals(object):
    """SIGTERM and SIGHUP raise SystemExit while inside, so the `with` blocks unwind and a replay removes its private copy
    (python's default for them ends the process with no cleanup: a run ended by a SIGTERM left 5 GB in $TMPDIR, 2026-12-19)."""

    def __init__(self) -> None:
        self.previous: Dict[int, Any] = {}

    def __enter__(self) -> None:
        def ended(signum: int, _frame: Optional[FrameType]) -> None:
            raise SystemExit(128 + signum)
        self.previous = {number: signal.signal(number, ended) for number in (signal.SIGTERM, signal.SIGHUP)}

    def __exit__(self, exc_type: Optional[Type[BaseException]], exc: Optional[BaseException],
                 traceback: Optional[TracebackType]) -> Literal[False]:
        for number, handler in self.previous.items():
            signal.signal(number, handler)
        return False


class Replay(object):
    """A throwaway Prometheus over a PRIVATE copy of a snapshot, for one run: the copy is taken so the
    snapshot itself (read-only on ci-runner) is never touched, and is removed with the process."""

    def __init__(self, snapshot: Snapshot, binary: str, jobs: int, files: Files, clock: Clock,
                 prometheus_at: Callable[[str], Prometheus], ready_timeout: float = 300) -> None:
        self.snapshot, self.binary, self.jobs, self.ready_timeout = snapshot, binary, jobs, ready_timeout
        self.clock, self.files, self.prometheus_at = clock, files, prometheus_at
        self.work: Optional[str] = None
        self.process: Optional["subprocess.Popen[bytes]"] = None

    def __enter__(self) -> Prometheus:
        started = self.clock.monotonic()
        self.work = self.files.make_scratch("backtest-replay-")
        log = os.path.join(self.work, "prometheus.log")
        try:
            prom = self._launch(self.work, log)
            self._await_ready(prom, log)
            self._check_version(prom)
        except BaseException:  # not only RuntimeError: a failed copy (OSError) or a signal also leaves the 5 GB copy behind
            self.__exit__(None, None, None)
            raise
        print("replay: Prometheus %s over %s, ready in %.0f s"
              % (self.snapshot.version, self.snapshot.directory, self.clock.monotonic() - started))
        return prom

    def _launch(self, work: str, log: str) -> Prometheus:
        data, config = os.path.join(work, "data"), os.path.join(work, "prometheus.yml")
        private_copy(self.snapshot.tsdb, data, self.files)
        _write_empty_config(config, self.files)
        port = int(free_port())
        with self.files.writer(log) as handle:  # stdout and stderr share the one open file, as `2>&1` does
            self.process = machine.spawn(replay_arguments(self.binary, config, data, port, self.jobs),
                                         machine.Ran(out=handle, err=handle), stdin=None)
        return self.prometheus_at("http://127.0.0.1:%d" % port)

    def _await_ready(self, prom: Prometheus, log: str) -> None:
        deadline = self.clock.monotonic() + self.ready_timeout
        while not prom.ready():
            if (self.process is not None and self.process.poll() is not None) or self.clock.monotonic() > deadline:
                raise RuntimeError("the replay Prometheus did not become ready:\n" + _tail(log, self.files))
            self.clock.sleep(1)

    def _check_version(self, prom: Prometheus) -> None:
        version = prom.get("/api/v1/status/buildinfo", {})["version"]
        if version != self.snapshot.version:
            raise RuntimeError("the replay Prometheus is %s, production ran %s: install the same version"
                               % (version, self.snapshot.version))

    def __exit__(self, exc_type: Optional[Type[BaseException]], exc: Optional[BaseException],
                 traceback: Optional[TracebackType]) -> Literal[False]:
        _stop_if_running(self.process)
        if self.work:
            self.files.remove_tree(self.work)
        return False
