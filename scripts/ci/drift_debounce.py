#!/usr/bin/env python3
# Purpose: The drift debounce: main's Identity takes replays its drift rows at most once per 30 minutes, the next run covering the commits between
"""THE DRIFT DEBOUNCE (the owner, 2026-12-03: "a 30-minute debounce of main's Identity takes dispatch ... at most one drift
run per 30 minutes, on the newest main, covering every commit since the last drift run"; docs/design/identity-no-drift.md,
"The drift legs' cost"; a footprint-based skip gate sat beside it until 2026-12-06, never skipping: every convergence
run republishes fills for all five countries). Main's Identity takes runs back to back (a median 1.3 minutes between one run's end and the next
one's start, 2026-11-25..12-03), each replaying every country's takes-drift rows. A run of main's full suite now leaves
them out -- the takes rows still run -- when the newest run that replayed them PASSED and ended under 30 minutes ago; the
next run that replays them covers every commit since. It is still a gate:

- a red drift run is never debounced: every run after it replays the rows until one passes, so a red stays red until a
  fix is judged, and a run that left them out never turns it green;
- when the pushes stop, nothing is left uncovered: the tail (identity-drift-debounce.yml, every 15 minutes) dispatches
  a full run on main once the newest run left the drift rows out, passed, nothing is queued or running, and the newest
  drift run ended 30 minutes ago;
- a drift red's culprit is still named: agentctl's blame reads the red's range from the newest green run that RAN its
  row (lib/agentctl/blameopen.py drift_judged_runs) and bisects every commit the left-out runs covered with the red
  run's own seeds (scripts/identity-drift-ci --for-red);

Fail-closed: an unreadable run list or job list replays the rows. Only main's full suite is debounced -- never the
nightly sweep (drift-twice), a takes-only, drift-only or explorer run, or a named recording (the preflight's `if`).

usage: drift_debounce.py preflight     env: GITHUB_RUN_ID, GITHUB_REPOSITORY, GH_TOKEN
         prints (GITHUB_OUTPUT lines) `drift-defer=true|false`, `drift-skip=<every code>` when deferred, `drift-groups`
         (each country's seed group when not: drift_groups) and `drift-debounce-why`
       drift_debounce.py tail          env: GITHUB_REPOSITORY, GH_TOKEN -- dispatches identity-takes.yml on main when due
Tested by drift_debounce_test.py."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from datetime import datetime
from typing import Any, Callable, Dict, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import drift_seeds  # noqa: E402
import identity_impact  # noqa: E402
from processes import machine  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402

DEBOUNCE_MINUTES = 30.0
WALK = 10  # the decided runs read, newest first, for the newest that replayed the drift rows
DECIDED = ("success", "failure", "timed_out")
WORKFLOW = "identity-takes.yml"
Run = Dict[str, Any]
Ran = Callable[[Run], Optional[bool]]  # whether a run replayed the drift rows; None: its jobs could not be read
Jobs = Callable[[Run], Optional[List[Dict[str, Any]]]]  # a run's jobs; None: they could not be read


# code -> the country the rows name (identity-model-convergence.yml's LEG_ROWS)
COUNTRY = {"pl": "poland", "de": "germany", "uk": "united-kingdom", "es": "spain", "us": "united-states"}
CODES = list(identity_impact.COUNTRIES)
ROW = re.compile(r"^takes-drift \(([a-z-]+)\)$")  # a country's one drift row (drift_seeds.py, 2026-12-03)
TIMEOUT = 60.0


def country_rows(jobs: List[Dict[str, Any]]) -> Dict[str, Dict[str, str]]:
    """{country: {row: conclusion}} of a run's takes-drift rows (the inner name after ` / `, as GitHub lists a call's)."""
    out: Dict[str, Dict[str, str]] = {}
    for job in jobs:
        name = str(job.get("name") or "").split(" / ")[-1]
        found = ROW.match(name)
        if found:
            out.setdefault(found.group(1), {})[name] = str(job.get("conclusion") or "")
    return out


class Forge:
    """Identity takes' runs and jobs on main, read through gh."""

    def __init__(self, github: tool_github.GitHub, repo: str) -> None:
        self.github, self.repo = github, repo

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        """Identity takes' newest runs on main (the previous run that ran is among them)."""
        answer = self.github.json(["run", "list", "--repo", self.repo, "--workflow", WORKFLOW, "--branch", "main",
                                   "--limit", "30", "--json", "databaseId,headSha,status,conclusion,updatedAt"], TIMEOUT)
        return answer if isinstance(answer, list) else None

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        answer = self.github.json(["run", "view", run, "--repo", self.repo, "--json", "jobs"], TIMEOUT)
        return answer.get("jobs") if isinstance(answer, dict) else None


@dataclass(frozen=True)
class Answer:
    yes: bool
    why: str


def ran_drift(jobs: Optional[List[Dict[str, Any]]]) -> Optional[bool]:
    """Whether a run's jobs hold a takes-drift row run to a verdict; None when they could not be read."""
    if jobs is None:
        return None
    return any(conclusion in DECIDED for rows in country_rows(jobs).values() for conclusion in rows.values())


def minutes_between(earlier: str, now: float) -> float:
    return (now - datetime.fromisoformat(earlier.replace("Z", "+00:00")).timestamp()) / 60


def decided_before(runs: List[Run], run_id: int) -> List[Run]:
    """The runs before run_id that decided (completed green or red), newest first."""
    return sorted((r for r in runs if int(r.get("databaseId") or 0) < run_id and r.get("status") == "completed"
                   and r.get("conclusion") in DECIDED), key=lambda r: int(r["databaseId"]), reverse=True)


def newest_drift_run(decided: List[Run], ran: Ran) -> "tuple[Optional[Run], str]":
    """(the newest of `decided` that replayed the drift rows, why none) -- walking at most WALK runs."""
    for run in decided[:WALK]:
        replayed = ran(run)
        if replayed is None:
            return None, f"run {run['databaseId']}'s jobs could not be read"
        if replayed:
            return run, ""
    return None, f"no drift run among the last {WALK} decided runs"


def defer(now: float, run_id: int, runs: Optional[List[Run]], ran: Ran) -> Answer:
    """Whether run `run_id` leaves its drift rows out: the newest drift run before it passed and ended under
    DEBOUNCE_MINUTES ago. Anything else -- a red one, none found, a read that failed -- replays them."""
    if runs is None:
        return Answer(False, "RUN: the run list could not be read")
    drift, why = newest_drift_run(decided_before(runs, run_id), ran)
    if drift is None:
        return Answer(False, f"RUN: {why}")
    if drift.get("conclusion") != "success":
        return Answer(False, f"RUN: the newest drift run {drift['databaseId']} is red -- every run replays until one passes")
    age = minutes_between(str(drift.get("updatedAt") or ""), now)
    if age < DEBOUNCE_MINUTES:
        return Answer(True, f"DEFER: drift run {drift['databaseId']} passed at {str(drift['headSha'])[:10]} {age:.0f} min ago; "
                            "the next drift run covers this commit")
    return Answer(False, f"RUN: the newest drift run {drift['databaseId']} ended {age:.0f} min ago")


def due(now: float, runs: Optional[List[Run]], ran: Ran) -> Answer:
    """Whether the tail dispatches a run now: the newest run left the drift rows out and passed, no run is queued or
    running, and the newest drift run ended DEBOUNCE_MINUTES ago."""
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
        return Answer(False, f"the newest run {newest['databaseId']} is red: the run that judges its fix replays the drift rows")
    return covering(now, newest, decided, ran)


def covering(now: float, newest: Run, decided: List[Run], ran: Ran) -> Answer:
    """due's last part: whether the green `newest` run left the drift rows out, and the newest drift run is old enough."""
    drift, why = newest_drift_run(decided, ran)
    if drift is newest:
        return Answer(False, f"covered: the newest run {newest['databaseId']} replayed the drift rows")
    left_out = f"run {newest['databaseId']} at {str(newest['headSha'])[:10]} left the drift rows out"
    if drift is None:  # none in reach replays them; one whose jobs could not be read waits for the next tick
        return Answer(not why.startswith("run "), f"{left_out}; {why}")
    age = minutes_between(str(drift.get("updatedAt") or ""), now)
    if age < DEBOUNCE_MINUTES:
        return Answer(False, f"not yet: {left_out}, and drift run {drift['databaseId']} ended {age:.0f} min ago")
    return Answer(True, f"{left_out}; the newest drift run {drift['databaseId']} ended {age:.0f} min ago")


# ── THE ROTATION (drift_seeds.py, 2026-12-03): each country's row replays the group after the one its newest drift row
# replayed (the same after a red; every group where none is read) ─────────────────────────────────────────────────────


def row_groups(jobs: List[Dict[str, Any]]) -> Dict[str, Tuple[str, str]]:
    """{code: (group, conclusion)} of a run's takes-drift rows run to a verdict (the group its step names, drift_seeds)."""
    codes = {name: code for code, name in COUNTRY.items()}
    out: Dict[str, Tuple[str, str]] = {}
    for job in jobs:
        found = ROW.match(str(job.get("name") or "").split(" / ")[-1])
        if found and found.group(1) in codes and job.get("conclusion") in DECIDED:
            out[codes[found.group(1)]] = (drift_seeds.group_of_job(job), str(job["conclusion"]))
    return out


def drift_groups(decided: List[Run], jobs_of: Jobs) -> Dict[str, str]:
    """{code: the seed group its row replays now}: next_group of the country's newest decided drift row among the WALK
    newest decided runs; every group (`all`) for a country with none there, or past a run whose jobs could not be read."""
    previous: Dict[str, Tuple[str, str]] = {}
    for run in decided[:WALK]:
        jobs = jobs_of(run)
        if jobs is None:
            break
        for code, row in row_groups(jobs).items():
            previous.setdefault(code, row)
    return {code: drift_seeds.next_group(previous.get(code)) for code in CODES}


# ── the adapters' side: gh, handed in by main() ──────────────────────────────────────────────────────────────────────


def jobs_reader(forge: Forge) -> Ran:
    return lambda run: ran_drift(forge.jobs(str(run["databaseId"])))


def cmd_preflight(forge: Forge, run_id: int, now: float) -> int:
    seen: Dict[str, Optional[List[Dict[str, Any]]]] = {}  # each run's jobs read once, for both answers

    def jobs_of(run: Run) -> Optional[List[Dict[str, Any]]]:
        key = str(run["databaseId"])
        if key not in seen:
            seen[key] = forge.jobs(key)
        return seen[key]

    runs = forge.runs()
    answer = defer(now, run_id, runs, lambda run: ran_drift(jobs_of(run)))
    groups = {} if answer.yes or runs is None else drift_groups(decided_before(runs, run_id), jobs_of)
    print(f"drift-defer={'true' if answer.yes else 'false'}")
    print(f"drift-skip={','.join(CODES) if answer.yes else ''}")
    print(f"drift-groups={drift_seeds.format_groups(groups)}")
    if groups:
        print(f"drift groups: {drift_seeds.format_groups(groups)}", file=sys.stderr)
    print(f"drift-debounce-why={answer.why}")
    print(f"drift debounce: {answer.why}", file=sys.stderr)
    return 0


def cmd_tail(forge: Forge, dispatcher: tool_dispatch.Dispatcher, now: float) -> int:
    answer = due(now, forge.runs(), jobs_reader(forge))
    print(f"drift debounce tail: {'DISPATCH' if answer.yes else 'nothing to do'} -- {answer.why}")
    if not answer.yes:
        return 0
    if dispatcher.dispatch(WORKFLOW, "main"):
        print(f"dispatched {WORKFLOW} on main: its drift rows cover every commit since the newest drift run")
        return 0
    print(f"::error title=drift debounce tail::could not dispatch {WORKFLOW} on main -- the next tick tries again")
    return 1


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    """The composition root: gh, the clock and the environment."""
    if list(argv) not in (["preflight"], ["tail"]):
        print("usage: drift_debounce.py preflight|tail (see the header)", file=sys.stderr)
        return 2
    forge = Forge(tool_github.GitHub.here(), env.get("GITHUB_REPOSITORY", ""))
    if argv[0] == "preflight":
        return cmd_preflight(forge, int(env.get("GITHUB_RUN_ID") or 0), machine.wall())
    gh = tool_github.GitHub(tool_process.SubprocessRunner(), dict(env), env.get("DISPATCH_GH") or "gh")
    return cmd_tail(forge, tool_dispatch.Dispatcher(gh, tool_dispatch.Settings.of(env)), machine.wall())


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment())))
