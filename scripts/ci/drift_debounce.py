#!/usr/bin/env python3
# Purpose: The drift debounce: main's Identity takes replays its drift rows at most once per 30 minutes, the next run covering the commits between
"""THE DRIFT DEBOUNCE (the owner, 2026-12-03: "a 30-minute debounce of main's Identity takes dispatch ... at most one drift
run per 30 minutes, on the newest main, covering every commit since the last drift run"; docs/design/identity-no-drift.md,
"The drift legs' cost"; a footprint-based skip gate sat beside it until 2026-12-06, never skipping: every convergence
run republishes fills for all five countries). Main's Identity takes runs back to back (a median 1.3 minutes between one run's end and the next
one's start, 2026-11-25..12-03), each replaying every country's takes-drift rows. A run of main's full suite now leaves
them out -- the takes rows still run -- when the newest run that replayed them PASSED and ended under 30 minutes ago; the
next run that replays them covers every commit since. The rule is run_debounce.py's, shared with the convergence
debounce (convergence_debounce.py). It is still a gate:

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
Tested by drift_debounce_test.py (the rule itself: run_debounce_test.py)."""
from __future__ import annotations

import os
import re
import sys
from typing import Any, Callable, Dict, List, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import drift_seeds  # noqa: E402
import identity_impact  # noqa: E402
import run_debounce  # noqa: E402
from processes import machine  # noqa: E402

WORKFLOW = "identity-takes.yml"
RULE = run_debounce.Rule(minutes=30.0, run="drift", ran="replayed the drift rows", left_out="left the drift rows out")
WALK = run_debounce.WALK
DECIDED = run_debounce.DECIDED
Run = run_debounce.Run
Jobs = Callable[[Run], run_debounce.Jobs]  # a run's jobs, by run


# code -> the country the rows name (identity-model-convergence.yml's LEG_ROWS)
COUNTRY = {"pl": "poland", "de": "germany", "uk": "united-kingdom", "es": "spain", "us": "united-states"}
CODES = list(identity_impact.COUNTRIES)
ROW = re.compile(r"^takes-drift \(([a-z-]+)\)$")  # a country's one drift row (drift_seeds.py, 2026-12-03)


def ran_drift(jobs: run_debounce.Jobs) -> run_debounce.Coverage:
    """Whether a run's jobs hold a takes-drift row run to a verdict."""
    return run_debounce.coverage(jobs, lambda name: bool(ROW.match(name)))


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


def cmd_preflight(forge: run_debounce.Forge, run_id: int, now: float) -> int:
    seen: Dict[str, run_debounce.Jobs] = {}  # each run's jobs read once, for both answers

    def jobs_of(run: Run) -> run_debounce.Jobs:
        key = str(run["databaseId"])
        if key not in seen:
            seen[key] = forge.jobs(key)
        return seen[key]

    runs = forge.runs()
    answer = run_debounce.defer(RULE, now, run_id, runs, lambda run: ran_drift(jobs_of(run)))
    groups = {} if answer.yes or runs is None else drift_groups(run_debounce.decided_before(runs, run_id), jobs_of)
    print(f"drift-defer={'true' if answer.yes else 'false'}")
    print(f"drift-skip={','.join(CODES) if answer.yes else ''}")
    print(f"drift-groups={drift_seeds.format_groups(groups)}")
    if groups:
        print(f"drift groups: {drift_seeds.format_groups(groups)}", file=sys.stderr)
    print(f"drift-debounce-why={answer.why}")
    print(f"drift debounce: {answer.why}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(run_debounce.main("drift_debounce.py", RULE, WORKFLOW, ran_drift, cmd_preflight, sys.argv[1:],
                               dict(machine.environment())))
