"""WHICH SELF-TESTS A PRECHECK RUNS (scripts/land_precheck.py's `scripttests` step): a pure plan over the change's
`run-script-tests --changed <merge base> --list` answer, the paths it changed and run-script-tests' durations cache.

A change under a script root selecting at most PRECHECK_SCRIPTTESTS_MAX tests runs them all, as before. Any other change
selecting tests -- a wider one, or one under no script root that selects tests by a name or a declared read (a spec
change selecting lint-registry-test.sh) -- runs those that fit a TIME BUDGET (PRECHECK_SCRIPTTESTS_BUDGET, 30 s of the
pool's wall time, predicted from each test's last PASS): the change's own tests first (the test or its tool changed), then
the quickest, and the rest are left to the landing check, the step saying how many ran and how many did not.
Until 2026-12-12 such a change ran none: 16 of the 7 days' 21 landing-check scripttests refusals were changes the
precheck skipped (12 past the cap, 4 under no script root). Replayed, 7 of the 12 failed a test this plan runs within
30 s; the 4 failed lint-registry-test.sh, which it runs whenever that test's last PASS took under 30 s (17-140 s by load).
Measured over 9 recent commits: the budgeted runs took 10-28 s of tests (one waited 177 s for its governor ticket first)."""
from __future__ import annotations

import heapq
import os
from dataclasses import dataclass
from enum import Enum
from typing import List, Mapping, Sequence, Set, Tuple

from pre_push_hook.precheck_refusals import touches_script_roots
from script_tests.script_tests_report import parsed_times
from script_tests.select.script_tests_changed import dir_of, stem

# a test with no recorded PASS (a new one, usually the change's own): about a slow self-test's share of the budget
UNKNOWN_SECONDS = 20
# run-script-tests' pool (its --jobs default): the budget is wall time over that many slots
SLOTS = 8


class Runs(Enum):
    ALL = "all"  # every test --changed selects: no names passed
    SOME = "some"  # only the named ones
    NONE = "none"  # nothing to run


@dataclass(frozen=True)
class ScriptTestPlan:
    runs: Runs
    tests: Tuple[str, ...] = ()
    note: str = ""


@dataclass(frozen=True)
class Limits:
    cap: int  # PRECHECK_SCRIPTTESTS_MAX: a script change selecting this many or fewer runs them all
    budget: float  # PRECHECK_SCRIPTTESTS_BUDGET: the predicted wall seconds any other selection may take


def listed_tests(listing: str) -> List[str]:
    """The test paths of a `run-script-tests --list` answer (a line each: path, tag, reason)."""
    return [line.split("\t", 1)[0] for line in listing.splitlines() if line.strip()]


def own_tests(tests: Sequence[str], changed: Sequence[str]) -> Set[str]:
    """The tests the change wrote: the test itself changed, or the tool of its name beside it."""
    keys = {(dir_of(path), stem(path.rsplit("/", 1)[-1])) for path in changed}
    return {t for t in tests if t in changed or (dir_of(t), stem(t.rsplit("/", 1)[-1])) in keys}


def fitting(order: Sequence[str], seconds: Sequence[float], budget: float) -> List[str]:
    """Of `order`, each test that, started in the first free of SLOTS slots, ends within `budget` (one that does not is
    passed over, the quicker ones after it still tried)."""
    slots = [0.0] * SLOTS
    chosen: List[str] = []
    for test, took in zip(order, seconds):
        if slots[0] + took <= budget:
            heapq.heapreplace(slots, slots[0] + took)
            chosen.append(test)
    return chosen


def budgeted(tests: Sequence[str], changed: Sequence[str], durations: str, budget: float) -> ScriptTestPlan:
    """The change's own tests first, then the quickest, as many as fit `budget`; the note says what ran and what not."""
    recorded = parsed_times(durations)
    own = own_tests(tests, changed)
    order = sorted(tests, key=lambda t: (t not in own, recorded.get(t, UNKNOWN_SECONDS), t))
    chosen = fitting(order, [max(recorded.get(t, UNKNOWN_SECONDS), 1) for t in order], budget)
    left = len(tests) - len(chosen)
    note = (f"{len(chosen)} of {len(tests)} selected self-tests ran within the {budget:g} s budget (own first, then the "
            f"quickest), {left} left to the landing check")
    return ScriptTestPlan(Runs.SOME if chosen else Runs.NONE, tuple(chosen), note)


def script_test_plan(code: int, listing: str, names: str, durations: str, limits: Limits) -> ScriptTestPlan:
    """What the step runs: every selected test (a script change within the cap, or whose list failed: the run then
    reports its own failure), none (nothing selected, or a list that failed outside the script roots), or the budgeted
    share of a wider or script-root-less selection."""
    tests, scripts = listed_tests(listing), touches_script_roots(names)
    if scripts and (code != 0 or 0 < len(tests) <= limits.cap):
        return ScriptTestPlan(Runs.ALL)
    if code != 0 or not tests:
        return ScriptTestPlan(Runs.NONE)
    return budgeted(tests, names.splitlines(), durations, limits.budget)


def durations_path(env: Mapping[str, str]) -> str:
    """Where run-script-tests keeps each test's last PASS seconds (its own default, scripts/run-script-tests)."""
    return env.get("RUN_SCRIPT_TESTS_DURATIONS") or os.path.join(env.get("HOME", ""), ".cache/kinowo-script-tests/durations.tsv")
