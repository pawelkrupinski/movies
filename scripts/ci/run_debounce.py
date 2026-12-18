#!/usr/bin/env python3
# Purpose: The debounce rule both gate workflows' debounces share: a run within N minutes of a green measured run leaves its measured rows out
"""THE DEBOUNCE RULE, shared by the drift debounce (drift_debounce.py: Identity takes' takes-drift rows, the owner
2026-12-03) and the convergence debounce (convergence_debounce.py: Identity model convergence's legs, the owner
2026-12-06). Pure over the runs and jobs the callers read: it touches no forge.

A run of main's suite leaves its MEASURED rows out when the newest run before it that ran them PASSED and ended under
`minutes` ago; the next run that runs them covers every commit since. It stays a gate:

- a red measured run is never debounced: every run after it runs the rows until one passes, so a red stays red until a
  fix is judged, and a run that left them out never turns it green (it is debounced only after a green);
- when the pushes stop, nothing is left uncovered: `due` says when a tail dispatches a full run on main -- the newest run
  left the rows out and passed, nothing is queued or running, and the newest measured run ended `minutes` ago;
- a red's culprit is still found: a bisect or blame reads its range from the newest green run that RAN the red's row
  (a run that left it out holds no such row), so the range covers every commit the left-out runs passed over.

Fail-closed: an unreadable run list or job list runs the rows. The rule is pure; below it, the adapters' side both
debounces share: the forge's runs and jobs (`Forge`) and the tail's dispatch (`cmd_tail`)."""
from __future__ import annotations

import enum
import os
import sys
from dataclasses import dataclass
from datetime import datetime
from typing import Any, Callable, Dict, List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
from processes import machine  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

WALK = 10  # the decided runs read, newest first, for the newest that ran the measured rows
DECIDED = ("success", "failure", "timed_out")
Run = Dict[str, Any]


class Coverage(enum.Enum):
    """What a run did with the measured rows."""
    RAN = "ran"            # at least one of them ran to a verdict
    LEFT_OUT = "left out"  # none did
    UNREAD = "unread"      # its jobs could not be read


Ran = Callable[[Run], Coverage]
Jobs = Optional[List[Dict[str, Any]]]  # a run's jobs; None: they could not be read


@dataclass(frozen=True)
class Rule:
    """One debounce: its window, and how its answers name the measured run and rows."""
    minutes: float
    run: str       # "drift": "the newest drift run"
    ran: str       # "replayed the drift rows"
    left_out: str  # "left the drift rows out"


@dataclass(frozen=True)
class Answer:
    yes: bool
    why: str


def coverage(jobs: Jobs, measured: Callable[[str], bool]) -> Coverage:
    """Whether `jobs` hold a job whose inner name (after ` / `, as GitHub lists a call's) is `measured` and ran to a
    verdict; UNREAD when they could not be read."""
    if jobs is None:
        return Coverage.UNREAD
    ran = any(measured(str(job.get("name") or "").split(" / ")[-1]) and job.get("conclusion") in DECIDED for job in jobs)
    return Coverage.RAN if ran else Coverage.LEFT_OUT


def minutes_between(earlier: str, now: float) -> float:
    return (now - datetime.fromisoformat(earlier.replace("Z", "+00:00")).timestamp()) / 60


def decided_before(runs: List[Run], run_id: int) -> List[Run]:
    """The runs before run_id that decided (completed green or red), newest first."""
    return sorted((r for r in runs if int(r.get("databaseId") or 0) < run_id and r.get("status") == "completed"
                   and r.get("conclusion") in DECIDED), key=lambda r: int(r["databaseId"]), reverse=True)


def newest_measured(rule: Rule, decided: List[Run], ran: Ran) -> "tuple[Optional[Run], str]":
    """(the newest of `decided` that ran the measured rows, why none) -- walking at most WALK runs."""
    for run in decided[:WALK]:
        seen = ran(run)
        if seen is Coverage.UNREAD:
            return None, f"run {run['databaseId']}'s jobs could not be read"
        if seen is Coverage.RAN:
            return run, ""
    return None, f"no {rule.run} run among the last {WALK} decided runs"


def defer(rule: Rule, now: float, run_id: int, runs: Optional[List[Run]], ran: Ran) -> Answer:
    """Whether run `run_id` leaves the measured rows out: the newest measured run before it passed and ended under
    rule.minutes ago. Anything else -- a red one, none found, a read that failed -- runs them."""
    if runs is None:
        return Answer(False, "RUN: the run list could not be read")
    measured, why = newest_measured(rule, decided_before(runs, run_id), ran)
    if measured is None:
        return Answer(False, f"RUN: {why}")
    if measured.get("conclusion") != "success":
        return Answer(False, f"RUN: the newest {rule.run} run {measured['databaseId']} is red -- every run runs "
                             "the rows until one passes")
    age = minutes_between(str(measured.get("updatedAt") or ""), now)
    if age < rule.minutes:
        return Answer(True, f"DEFER: {rule.run} run {measured['databaseId']} passed at {str(measured['headSha'])[:10]} "
                            f"{age:.0f} min ago; the next {rule.run} run covers this commit")
    return Answer(False, f"RUN: the newest {rule.run} run {measured['databaseId']} ended {age:.0f} min ago")


def due(rule: Rule, now: float, runs: Optional[List[Run]], ran: Ran) -> Answer:
    """Whether the tail dispatches a run now: the newest run left the measured rows out and passed, no run is queued or
    running, and the newest measured run ended rule.minutes ago."""
    if runs is None:
        return Answer(False, "the run list could not be read")
    busy = [r for r in runs if r.get("status") != "completed"]
    if busy:
        return Answer(False, f"run {busy[0]['databaseId']} is {busy[0].get('status')}: it, or the run after it, covers main")
    decided = decided_before(runs, sys.maxsize)
    if not decided:
        return Answer(False, "no decided run")
    newest = decided[0]
    if newest.get("conclusion") != "success":
        return Answer(False, f"the newest run {newest['databaseId']} is red: the run that judges its fix {rule.ran}")
    return covering(rule, now, newest, decided, ran)


def covering(rule: Rule, now: float, newest: Run, decided: List[Run], ran: Ran) -> Answer:
    """due's last part: whether the green `newest` run left the rows out, and the newest measured run is old enough."""
    measured, why = newest_measured(rule, decided, ran)
    if measured is newest:
        return Answer(False, f"covered: the newest run {newest['databaseId']} {rule.ran}")
    left_out = f"run {newest['databaseId']} at {str(newest['headSha'])[:10]} {rule.left_out}"
    if measured is None:  # none in reach ran them; one whose jobs could not be read waits for the next tick
        return Answer(not why.startswith("run "), f"{left_out}; {why}")
    age = minutes_between(str(measured.get("updatedAt") or ""), now)
    if age < rule.minutes:
        return Answer(False, f"not yet: {left_out}, and {rule.run} run {measured['databaseId']} ended {age:.0f} min ago")
    return Answer(True, f"{left_out}; the newest {rule.run} run {measured['databaseId']} ended {age:.0f} min ago")


# ── the adapters' side: gh, handed in by each debounce's main() ────────────────────────────────────────────────────────
TIMEOUT = 60.0


class Forge:
    """A workflow's runs and jobs on main, read through gh."""

    def __init__(self, github: tool_github.GitHub, repo: str, workflow: str) -> None:
        self.github, self.repo, self.workflow = github, repo, workflow

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        """The workflow's newest runs on main (the previous run that ran the rows is among them)."""
        answer = self.github.json(["run", "list", "--repo", self.repo, "--workflow", self.workflow, "--branch", "main",
                                   "--limit", "30", "--json", "databaseId,headSha,status,conclusion,updatedAt"], TIMEOUT)
        return answer if isinstance(answer, list) else None

    def jobs(self, run: str) -> Jobs:
        answer = self.github.json(["run", "view", run, "--repo", self.repo, "--json", "jobs"], TIMEOUT)
        return answer.get("jobs") if isinstance(answer, dict) else None


def cmd_tail(rule: Rule, forge: Forge, covered: Callable[[Jobs], Coverage], dispatcher: tool_dispatch.Dispatcher,
             now: float) -> int:
    """The tail's tick: a full run of the forge's workflow on main when `due`, its rows covering every commit since."""
    answer = due(rule, now, forge.runs(), lambda run: covered(forge.jobs(str(run["databaseId"]))))
    print(f"{rule.run} debounce tail: {'DISPATCH' if answer.yes else 'nothing to do'} -- {answer.why}")
    if not answer.yes:
        return 0
    if dispatcher.dispatch(forge.workflow, "main"):
        print(f"dispatched {forge.workflow} on main: it covers every commit since the newest {rule.run} run")
        return 0
    print(f"::error title={rule.run} debounce tail::could not dispatch {forge.workflow} on main -- the next tick tries again")
    return 1


Preflight = Callable[[Forge, int, float], int]  # a debounce's preflight: (forge, this run's id, now) -> exit


def main(tool: str, rule: Rule, workflow: str, covered: Callable[[Jobs], Coverage], preflight: Preflight,
         argv: Sequence[str], env: Mapping[str, str]) -> int:
    """A debounce's composition root: gh, the clock and the environment, for its `preflight` or the shared tail."""
    if list(argv) not in (["preflight"], ["tail"]):
        print(f"usage: {tool} preflight|tail (see the header)", file=sys.stderr)
        return 2
    files = Files.here()
    forge = Forge(tool_github.GitHub.here(files), env.get("GITHUB_REPOSITORY", ""), workflow)
    if argv[0] == "preflight":
        return preflight(forge, int(env.get("GITHUB_RUN_ID") or 0), machine.wall())
    gh = tool_github.GitHub(tool_process.SubprocessRunner(), dict(env), files, env.get("DISPATCH_GH") or "gh")
    return cmd_tail(rule, forge, covered, tool_dispatch.Dispatcher(gh, tool_dispatch.Settings.of(env), machine), machine.wall())
