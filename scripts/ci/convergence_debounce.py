#!/usr/bin/env python3
# Purpose: The convergence debounce: main's Identity model convergence runs its legs at most once per 30 minutes, the next run covering the commits between
"""THE CONVERGENCE DEBOUNCE (the owner, 2026-12-06, "2 a+b": debounce Identity model convergence the way the drift rows
are; docs/design/identity-no-drift.md, "The convergence legs' cost"). Main's convergence runs back to back -- one lane,
~30 runs a day, ~204 leg-minutes each, about 720 runner-hours a week -- and a per-country footprint gate saves nothing:
every range reaches all five countries. A run of main's suite now leaves every leg out when the newest run that ran the
legs PASSED and ended under 30 minutes ago; its preflight still dispatches its Identity takes run (whose drift rows have
a debounce of their own, drift_debounce.py), and the next run that runs the legs covers every commit since. Measured
over 2026-11-22..12-06's dispatches: 38% fewer leg runs, a red found 23 minutes later on average.

It stays a gate, by the rule run_debounce.py holds for both debounces:
- a red convergence run is never debounced: every run after it runs the legs until one passes, and a run that left them
  out comes only after a green one, so it never turns a red green;
- a quiet main is covered: the tail (identity-drift-debounce.yml, every 15 minutes) dispatches a full run on main once
  the newest run left the legs out, passed, nothing is queued or running, and the newest leg run ended 30 minutes ago;
- a red's culprit is still found: convergence-bisect.yml bisects from the newest run whose `convergence (<country>)`
  row PASSED (convergence_bisect.py last_green), and a run that left the legs out holds no such row, so the bisect
  covers every commit the left-out runs passed over.

Fail-closed: an unreadable run list or job list runs the legs. Only main's suite is debounced -- never the daily full run
(drift-twice), a named recording, a reuse, a takes base, or a profile, JVM-options or runner experiment (the
preflight's `if`).

usage: convergence_debounce.py preflight   env: GITHUB_RUN_ID, GITHUB_REPOSITORY, GH_TOKEN
         prints (GITHUB_OUTPUT lines) `debounced=true|false` and `debounce-why`
       convergence_debounce.py tail        env: GITHUB_REPOSITORY, GH_TOKEN -- dispatches the suite on main when due
Tested by convergence_debounce_test.py (the rule itself: run_debounce_test.py)."""
from __future__ import annotations

import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_debounce  # noqa: E402
from processes import machine  # noqa: E402

WORKFLOW = "identity-model-convergence.yml"
RULE = run_debounce.Rule(minutes=30.0, run="convergence", ran="ran the legs", left_out="left the legs out")
LEG = re.compile(r"^convergence \([a-z-]+\)$")  # a country's full leg (country-convergence-leg.yml), as the bisect reads it


def ran_legs(jobs: run_debounce.Jobs) -> run_debounce.Coverage:
    """Whether a run's jobs hold a country's full convergence row run to a verdict."""
    return run_debounce.coverage(jobs, lambda name: bool(LEG.match(name)))


def cmd_preflight(forge: run_debounce.Forge, run_id: int, now: float) -> int:
    answer = run_debounce.defer(RULE, now, run_id, forge.runs(), lambda run: ran_legs(forge.jobs(str(run["databaseId"]))))
    print(f"debounced={'true' if answer.yes else 'false'}")
    print(f"debounce-why={answer.why}")
    print(f"convergence debounce: {answer.why}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(run_debounce.main("convergence_debounce.py", RULE, WORKFLOW, ran_legs, cmd_preflight, sys.argv[1:],
                               dict(machine.environment())))
