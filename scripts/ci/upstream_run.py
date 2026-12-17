#!/usr/bin/env python3
"""ONE RESOLVER FOR UPSTREAM RUNS: which run of the producing workflow a workflow_run-triggered workflow reads.

Every workflow started by another workflow's run picks its input here, through .github/actions/upstream-run in its plan
job (UpstreamRunSpec holds them to it). Before, each chose for itself, and each choice went wrong once:

- the live drift check ran only after a SUCCESSFUL recording and skipped its one job otherwise -- and a run whose only
  job is skipped shows green: run index 1493 compared nothing after recording 1476 failed;
- the findings report took the triggering run whatever its end: run 3139 went red with "run 3136 left no country's
  findings" after recording 3136 failed before any convergence row wrote them -- red for lack of input, not a finding.

The rule, one for all:

- a run dispatched by hand reads the run it names (`run-id`), whatever its age: someone chose it;
- a producing run on main that succeeded is read;
- one that failed, did not end in success, or ran off main is passed over for the NEWEST successful run on main, said as
  a warning -- and when none is newer than --max-age-hours (default 48; 0 lifts the limit), the step fails: a stale input
  checks nothing. With --on-fallback skip it is passed over for nothing instead (an empty run, said as a notice): for a
  consumer whose result on an older input would only repeat what it already said;
- no run named and no trigger (a scheduled backstop) takes the newest successful run on main, as a fallback.

Prints the run id on stdout (empty when skipped); every reason on stderr, as a GitHub annotation. Lists runs through
gh, or $KINOWO_GH.

Run:  python3 scripts/ci/upstream_run.py --workflow NAME [--trigger RUN] [--conclusion C --branch B] [--repo O/R]
                                         [--max-age-hours 48] [--on-fallback newest|skip]
Test: python3 scripts/ci/upstream_run_test.py
"""
from __future__ import annotations

import argparse
import datetime
import json
import os
import sys
from typing import Callable, List, Optional, Sequence, Tuple, Union

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import gh_bounded  # noqa: E402

MAX_AGE_HOURS = 48
RunId = Union[int, str]  # a listed run's databaseId is a number, a named trigger's is the text it was typed as
Runs = List[Tuple[RunId, datetime.datetime]]


def successful_runs(workflow: str, repo: str) -> Runs:
    """The workflow's successful runs on main, newest first by creation time (a status-filtered listing is not in
    creation order: identity_newest_recording in scripts/identity-tools)."""
    out = gh_bounded.gh(["run", "list", "-R", repo, "--workflow", workflow, "--status", "success", "--branch", "main",
                         "-L", "50", "--json", "databaseId,createdAt"])
    runs = [(r["databaseId"], parsed(r["createdAt"])) for r in json.loads(out or "[]")]
    return sorted(runs, key=lambda r: r[1], reverse=True)


def parsed(stamp: str) -> datetime.datetime:
    return datetime.datetime.fromisoformat(stamp.replace("Z", "+00:00"))


def taken_as_is(trigger: str, conclusion: str, branch: str) -> bool:
    """The trigger itself is read: dispatched by hand, or a success on main."""
    return bool(trigger) and (not conclusion or (conclusion == "success" and branch == "main"))


def _why(trigger: str, conclusion: str, branch: str, workflow: str) -> str:
    """Why the triggering run is not the one to read."""
    if not trigger:
        return "no %s run named" % workflow
    return "%s run %s %s" % (workflow, trigger, "ran off main (%s)" % branch if branch != "main" else "ended %s" % conclusion)


def _no_fresh_run(why: str, workflow: str, runs: Runs, max_age_hours: int) -> str:
    """The message when no successful run on main is fresh enough: the condition alone on its first line, the one the error
    annotation carries and a red is told apart by; why the trigger was passed over on the second."""
    newest = ("; the newest successful one is %s, created %s" % (runs[0][0], runs[0][1].isoformat())
              if runs else "; there is no successful one")
    limit = " is newer than %d h" % max_age_hours if max_age_hours else ""
    return "no successful %s run on main%s%s\n%s" % (workflow, limit, newest, why)


def choose(trigger: str, conclusion: str, branch: str, runs: Runs, now: datetime.datetime,
           max_age_hours: int = MAX_AGE_HOURS, workflow: str = "the producing workflow",
           on_fallback: str = "newest") -> Tuple[Optional[RunId], str]:
    """(run id, message) for the run read; ("", message) when skipped; (None, message) when none may be.
    `max_age_hours` 0 is no limit."""
    if trigger and not conclusion:
        return trigger, "reading %s run %s, as dispatched" % (workflow, trigger)
    if taken_as_is(trigger, conclusion, branch):
        return trigger, "reading %s run %s, which just succeeded" % (workflow, trigger)
    why = _why(trigger, conclusion, branch, workflow)
    if trigger and on_fallback == "skip":
        return "", "%s: nothing to read, and this workflow reads no older run in its place" % why
    fresh = [(run, at) for run, at in runs if not max_age_hours or now - at <= datetime.timedelta(hours=max_age_hours)]
    if not fresh:
        return None, _no_fresh_run(why, workflow, runs, max_age_hours)
    run, at = fresh[0]
    return run, "%s: reading the newest successful run on main instead, %s (created %s)" % (why, run, at.isoformat())


DOCSTRING = __doc__ or ""  # None under python -OO


def _parse_args(argv: Optional[Sequence[str]]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    parser.add_argument("--workflow", required=True, help="the producing workflow's name")
    parser.add_argument("--trigger", default="", help="the run named or triggering; empty: none")
    parser.add_argument("--conclusion", default="", help="the triggering run's; empty: dispatched")
    parser.add_argument("--branch", default="main")
    parser.add_argument("--repo", default=ci_machine.environment().get("KINOWO_REPO", "pawelkrupinski/movies"))
    parser.add_argument("--max-age-hours", type=int, default=MAX_AGE_HOURS)
    parser.add_argument("--on-fallback", choices=("newest", "skip"), default="newest")
    return parser.parse_args(argv)


def _announce(run: Optional[RunId], message: str, as_is: bool) -> int:
    """The verdict's message on stderr (an error where there is no run) and the run id on stdout; the exit code."""
    if run is None:
        print("::error::%s" % message, file=sys.stderr)
        return 1
    print(("%s" if as_is else "::notice::%s" if run == "" else "::warning::%s") % message, file=sys.stderr)
    print(run)
    return 0


def main(argv: Optional[Sequence[str]], now: datetime.datetime, listing: Optional[Callable[[], Runs]] = None) -> int:
    args = _parse_args(argv)
    if args.trigger and not args.trigger.isdigit():
        print("::error::the upstream run is a run id, not %r" % args.trigger, file=sys.stderr)
        return 1
    as_is = taken_as_is(args.trigger, args.conclusion, args.branch)
    needs_listing = not as_is and not (args.trigger and args.on_fallback == "skip")
    runs = (listing or (lambda: successful_runs(args.workflow, args.repo)))() if needs_listing else []
    run, message = choose(args.trigger, args.conclusion, args.branch, runs, now, args.max_age_hours, args.workflow,
                          args.on_fallback)
    return _announce(run, message, as_is)


if __name__ == "__main__":
    sys.exit(main(None, datetime.datetime.fromtimestamp(ci_machine.wall(), datetime.timezone.utc)))
