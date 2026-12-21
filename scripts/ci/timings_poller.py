#!/usr/bin/env python3
# Purpose: Report every completed GitHub Actions run's timings to Prometheus from outside Actions (monitoring-1's timer)
"""THE CI TIMINGS POLLER (the owner, 2026-12-01: "it clutters the actions"): every completed run of the repository's
workflows is reported -- each job's and step's time, ci_timings.py's series for the "CI — build timings" board -- by a
systemd timer on monitoring-1 (infra/nix/modules/roles/ci-timings-poller.nix), never by a run of its own in Actions.
It replaced .github/workflows/report-timings.yml, which started one `workflow_run` run per run (and the `timings` jobs of
the four token-dispatched workflows, which GitHub starts no `workflow_run` for). Never inside the run it reports (the
owner, 2026-11-07: a `timings` job made the run wait for a runner, and everything waiting on it). After each Main run
on main it also pushes that commit's code-quality series (quality_metrics.py, the "Code quality" board).

A PASS: list the runs completed in the last LOOKBACK_SECONDS (by creation), leave out the ones already settled (the
checkpoint: a run is keyed by its id and attempt, so a re-run is reported again), and report the oldest `--limit` of
the rest; a cancelled run is settled unreported (as before: a cancelled run is charted nowhere). A report that fails is
tried again next pass, and settled unreported after GIVE_UP_AFTER failures. Reporting twice pushes the same samples
(every one stamped at the run's start), so a lost checkpoint costs API calls, never a wrong chart.

It never fails into anything: an error is a line in its journal (VictoriaLogs) and a sample of its own health gauges,
pushed beside the timings (charted on the "CI — build timings" board):

    # TYPE kinowo_timings_poller_last_pass_timestamp_seconds gauge
    # TYPE kinowo_timings_poller_lag_seconds gauge
    # TYPE kinowo_timings_poller_runs gauge

  last_pass_timestamp_seconds  when a pass last listed the runs (stops rising when GitHub or the token fails)
  lag_seconds                  how long the oldest completed run still unreported has waited (0 when none)
  runs{outcome}                this pass's runs: reported, failed, skipped (cancelled), waiting (past the pass's bound)

Run:  GH_TOKEN=... timings_poller.py --repo OWNER/REPO --state DIR --otlp-endpoint URL [--limit N]
      (on monitoring-1, infra/nix/files/ci_timings_poller_host.py mints GH_TOKEN as the kinowo-lander App first)
Test: python3 scripts/ci/timings_poller_test.py"""
from __future__ import annotations

import argparse
import io
import os
import sys
from dataclasses import dataclass, field
from typing import Any, Dict, List, Mapping, Optional, Protocol, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import ci_timings  # noqa: E402
import grafana_otlp  # noqa: E402
import quality_metrics  # noqa: E402
import tool_git  # noqa: E402
from report_fields import parse_instant  # noqa: E402
from trend_records import iso  # noqa: E402
from seams.tool_clock import SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_state import JsonState  # noqa: E402

Record = Dict[str, Any]
# How far back a pass lists runs, by creation (and how long a settled run is remembered): a run that completes more than
# a day after it was created is never listed -- report it by hand (ci_timings.py --run-id N --push).
LOOKBACK_SECONDS = 24 * 3600
GIVE_UP_AFTER = 3
DEFAULT_LIMIT = 12
SERVICE = "kinowo-ci-timings-poller"
MAIN_WORKFLOW = ".github/workflows/main.yml"
MOVIES_URL = "https://github.com/pawelkrupinski/movies.git"
AGENTCTL_URL = "https://github.com/pawelkrupinski/agentctl.git"
# Every git call is bounded: a hung fetch ends the pass's one report, never the timer.
GIT_TIMEOUT_SECONDS = 300


def epoch(instant: str) -> float:
    return parse_instant(instant).timestamp()


@dataclass(frozen=True)
class Completed:
    """One completed run as the poller judges it; `record` is the API's run, handed to ci_timings whole."""
    key: str  # "<id>/<attempt>"
    created: float
    completed: float
    cancelled: bool
    quality: bool  # a Main run on main: its commit's code-quality series too
    record: Record = field(compare=False, repr=False)


def completed_of(record: Record) -> Completed:
    return Completed(
        key="%s/%s" % (record["id"], record.get("run_attempt", 1)), created=epoch(record["created_at"]),
        completed=epoch(record["updated_at"]), cancelled=record.get("conclusion") == "cancelled",
        quality=record.get("path") == MAIN_WORKFLOW and record.get("head_branch") == "main", record=record)


@dataclass(frozen=True)
class Checkpoint:
    """The settled runs (key -> creation epoch, dropped past the lookback) and the failed tries of the unsettled."""
    done: Dict[str, float]
    tries: Dict[str, int]

    @staticmethod
    def of(saved: Mapping[str, Any]) -> "Checkpoint":
        return Checkpoint(dict(saved.get("done", {})), dict(saved.get("tries", {})))

    def saved(self) -> Dict[str, Any]:
        return {"done": self.done, "tries": self.tries}


@dataclass(frozen=True)
class Plan:
    report: Tuple[Completed, ...]  # the oldest unsettled, at most the pass's bound
    skipped: Tuple[Completed, ...]  # cancelled: settled unreported
    waiting: Tuple[Completed, ...]  # unsettled past the bound: the next pass's


def plan(runs: Sequence[Completed], checkpoint: Checkpoint, limit: int) -> Plan:
    """What this pass reports: the oldest-completed unsettled runs first, at most `limit`."""
    due = sorted((run for run in runs if run.key not in checkpoint.done), key=lambda run: (run.completed, run.key))
    wanted = [run for run in due if not run.cancelled]
    return Plan(tuple(wanted[:limit]), tuple(run for run in due if run.cancelled), tuple(wanted[limit:]))


def failures(outcomes: Mapping[str, Optional[str]]) -> Dict[str, str]:
    """The reports that failed, and why."""
    return {key: why for key, why in outcomes.items() if why}


def given_up(the_plan: Plan, failed: Mapping[str, str], tries: Mapping[str, int]) -> List[Completed]:
    """The failed runs that reached GIVE_UP_AFTER tries with this one."""
    return [run for run in the_plan.report if run.key in failed and tries.get(run.key, 0) + 1 >= GIVE_UP_AFTER]


def finished(the_plan: Plan, failed: Mapping[str, str], tries: Mapping[str, int]) -> List[Completed]:
    """The runs this pass settles: reported, cancelled, and failed for the last time."""
    reported = [run for run in the_plan.report if run.key not in failed]
    return reported + list(the_plan.skipped) + given_up(the_plan, failed, tries)


def settled(checkpoint: Checkpoint, the_plan: Plan, failed: Mapping[str, str], now: float) -> Checkpoint:
    """The checkpoint after the pass: the finished runs settled, every other failure's try counted (a run that failed
    and is not retried this pass keeps no count), and every run created before the lookback dropped (the listing no
    longer shows it)."""
    done = {**checkpoint.done, **{run.key: run.created for run in finished(the_plan, failed, checkpoint.tries)}}
    tries = {key: checkpoint.tries.get(key, 0) + 1 for key in failed if key not in done}
    return Checkpoint({key: created for key, created in done.items() if created >= now - LOOKBACK_SECONDS}, tries)


def lag(the_plan: Plan, failed: Mapping[str, str], now: float) -> float:
    """How long the oldest completed run still unreported after the pass has waited; 0 when none."""
    pending = [run.completed for run in the_plan.report if run.key in failed] + [run.completed for run in the_plan.waiting]
    return max(0.0, now - min(pending)) if pending else 0.0


def health(the_plan: Plan, failed: Mapping[str, str], now: float) -> grafana_otlp.Json:
    """The poller's own gauges for this pass (the header), stamped now."""
    stamp = str(int(now) * 1000000000)
    counts = {"reported": len(the_plan.report) - len(failed), "failed": len(failed),
              "skipped": len(the_plan.skipped), "waiting": len(the_plan.waiting)}
    runs = [grafana_otlp.point(stamp, n, {"outcome": outcome}) for outcome, n in sorted(counts.items())]
    return grafana_otlp.document(SERVICE, [
        grafana_otlp.gauge("kinowo_timings_poller_last_pass_timestamp_seconds", [grafana_otlp.point(stamp, now, {})]),
        grafana_otlp.gauge("kinowo_timings_poller_lag_seconds", [grafana_otlp.point(stamp, lag(the_plan, failed, now), {})]),
        grafana_otlp.gauge("kinowo_timings_poller_runs", runs)])


def summary(the_plan: Plan, failed: Mapping[str, str], now: float) -> List[str]:
    """The pass's journal lines: each failure, then the counts."""
    lines = ["ci-timings-poller: run %s not reported: %s" % (key, why) for key, why in sorted(failed.items())]
    return lines + ["ci-timings-poller: reported=%d failed=%d skipped=%d waiting=%d lag=%ds" % (
        len(the_plan.report) - len(failed), len(failed), len(the_plan.skipped), len(the_plan.waiting),
        lag(the_plan, failed, now))]


# ---------------------------------------------------------------- the ports and the pass

class Runs(Protocol):
    def completed_runs(self, created_since: str) -> List[Record]: ...


class Reporter(Protocol):
    def report(self, run: Completed) -> Optional[str]: ...  # why it was not reported, or None


class State(Protocol):
    def load(self, default: Any = None) -> Any: ...

    def save(self, value: Any) -> None: ...


def attempted(reporter: Reporter, run: Completed) -> Optional[str]:
    """The report's failure, an exception's included: one run's error never ends the pass."""
    try:
        return reporter.report(run)
    except Exception as error:  # noqa: BLE001 -- see the header: never fail into anything
        return "%s: %s" % (type(error).__name__, error)


def poll(runs: Runs, reporter: Reporter, state: State, pusher: ci_timings.Pusher, now: float, limit: int) -> List[str]:
    """One pass: read the checkpoint and the runs, decide, report, then write the checkpoint and the health gauges."""
    checkpoint = Checkpoint.of(state.load({}))
    listed = [completed_of(record) for record in runs.completed_runs(iso(now - LOOKBACK_SECONDS))]
    the_plan = plan(listed, checkpoint, limit)
    failed = failures({run.key: attempted(reporter, run) for run in the_plan.report})
    state.save(settled(checkpoint, the_plan, failed, now).saved())
    unpushed = pusher(health(the_plan, failed, now))
    return summary(the_plan, failed, now) + (["ci-timings-poller: health not pushed: %s" % unpushed] if unpushed else [])


# ---------------------------------------------------------------- the reporters

# What quality_metrics reads of a revision, fetched in ONE request before it reads: left to the promisor's lazy fetch,
# every blob was a connection of its own (1400 of them for the migration counter's tools), and a cold read failed on one
# refused connection (`could not fetch <oid> from promisor remote`, 2026-12-02). The movies roots are the sparse checkout
# report-timings.yml read the baselines through; a root ending in `/*` is that directory's own files only.
MOVIES_READS = ("test/resources/*", "scripts/", ".github/scripts/", "android/scripts/", "ios/scripts/", "infra/bin/",
                "infra/nix/bin/", "infra/nix/files/", "infra/version-dashboard/scripts/")
AGENTCTL_READS = ("quality/", "tests/")


def read_by(path: str, roots: Sequence[str]) -> bool:
    """Whether quality_metrics may read `path`: under a root, or a file of a `<dir>/*` root's own directory."""
    return any(path.startswith(root[:-1]) and "/" not in path[len(root) - 1:] if root.endswith("/*")
               else path.startswith(root) for root in roots)


def wanted_blobs(listing: str, roots: Sequence[str]) -> List[str]:
    """The blob ids of an `ls-tree -r` listing that quality_metrics may read."""
    found = []
    for line in listing.splitlines():
        meta, _, path = line.partition("\t")
        fields = meta.split()
        if len(fields) == 3 and fields[1] == "blob" and read_by(path, roots):
            found.append(fields[2])
    return found


def lines_of(blobs: Sequence[str]) -> str:
    """Each blob on a line of its own."""
    return "".join(blob + "\n" for blob in blobs)


class Clones:
    """Blobless clones of movies (one commit deep per fetch) and agentctl, kept under `root` between passes: what
    quality_metrics reads a revision's baselines from, its blobs fetched in one request (MOVIES_READS)."""

    def __init__(self, root: str, movies_url: str = MOVIES_URL, agentctl_url: str = AGENTCTL_URL) -> None:
        self.root, self.movies_url, self.agentctl_url = root, movies_url, agentctl_url

    def git(self, *args: str, input: Optional[str] = None) -> str:
        done = tool_git.Git.here(self.root).call(*args, timeout=GIT_TIMEOUT_SECONDS, quiet=True, input=input)
        if done.code != 0:
            raise tool_git.Failed(done.code, ["git", *args], done.stdout, done.stderr)
        return done.stdout

    def fetched(self, name: str, url: str, rev: str, roots: Sequence[str], *refs: str) -> str:
        """The clone `name`, made when missing (`init` keeps an existing one), with `refs` fetched from `url` and the
        blobs under `roots` at `rev` fetched in one request."""
        self.git("init", "-q", "--bare", name)
        for key, value in (("url", url), ("promisor", "true"), ("partialclonefilter", "blob:none")):
            self.git("-C", name, "config", "remote.origin." + key, value)
        self.git("-C", name, "fetch", "-q", "--filter=blob:none", "origin", *refs)
        blobs = wanted_blobs(self.git("-C", name, "ls-tree", "-r", rev), roots)
        self.git("-C", name, "-c", "fetch.negotiationAlgorithm=noop", "fetch", "-q", "--no-tags", "--no-write-fetch-head",
                 "--filter=blob:none", "--stdin", "origin", input=lines_of(blobs))
        return os.path.join(self.root, name)

    def at(self, sha: str) -> Tuple[str, str]:
        """The movies clone holding `sha`, and the agentctl clone at its main."""
        return (self.fetched("movies.git", self.movies_url, sha, MOVIES_READS, "--depth=1", sha),
                self.fetched("agentctl.git", self.agentctl_url, "main", AGENTCTL_READS, "+refs/heads/main:refs/heads/main"))


class RunReporter:
    """A run's timings (ci_timings.handle; its printed table left out of the journal), and after a Main run on main its
    commit's code-quality series."""

    def __init__(self, github: ci_timings.GitHub, pusher: ci_timings.Pusher, clones: Clones) -> None:
        self.github, self.pusher, self.clones = github, pusher, clones

    def report(self, run: Completed) -> Optional[str]:
        return self.timings(run) or (self.quality(run) if run.quality else None)

    def timings(self, run: Completed) -> Optional[str]:
        return ci_timings.handle(self.github, run.record, self.pusher, io.StringIO())

    def quality(self, run: Completed) -> Optional[str]:
        sha = run.record["head_sha"]
        movies, agentctl = self.clones.at(sha)
        return self.pusher(quality_metrics.revision_payload(movies, sha, agentctl, "main"))


def options(argv: Optional[Sequence[str]]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Report every completed run's timings (GH_TOKEN reads the runs).")
    parser.add_argument("--repo", required=True)
    parser.add_argument("--state", required=True, help="the checkpoint's and the clones' directory")
    parser.add_argument("--otlp-endpoint", required=True, help="Prometheus's OTLP receiver: http://host:9090/api/v1/otlp/v1/metrics")
    parser.add_argument("--limit", type=int, default=DEFAULT_LIMIT, help="runs reported per pass at most")
    return parser.parse_args(argv)


def main(argv: Optional[Sequence[str]] = None) -> int:
    args = options(argv)
    github = ci_timings.GitHub(args.repo)
    pusher: ci_timings.Pusher = lambda payload: grafana_otlp.post_receiver(payload, args.otlp_endpoint)  # noqa: E731
    reporter = RunReporter(github, pusher, Clones(args.state))
    state = JsonState(Files.here(), os.path.join(args.state, "checkpoint.json"))
    try:
        lines = poll(github, reporter, state, pusher, SystemClock().wall(), args.limit)
    except Exception as error:  # noqa: BLE001 -- the listing or the checkpoint failed: said, and tried next pass
        lines = ["ci-timings-poller: pass failed: %s: %s" % (type(error).__name__, error)]
    print("\n".join(lines))
    return 0


if __name__ == "__main__":
    sys.exit(main())
