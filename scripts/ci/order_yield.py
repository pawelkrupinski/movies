#!/usr/bin/env python3
# Purpose: Order independence's plan: whether the run is due and whether it yields the movies-measure lane to a running Code reports run
"""ORDER INDEPENDENCE'S PLAN (the owner, 2026-12-31): prints `due=` and `yield=` for the workflow's seed job.

Its scala and android legs run on movies-measure, where the weekly Code reports mutation run also needs every runner (a
fortnightly run held both for hours while 25 mutation rows queued). So a run that is DUE yields to a Code reports run
that is queued or running, by the SAME pure rule the per-landing mutation pass uses (mutation_yield.should_yield): `due`
is then false (every leg skips), `yield` true, and the `yielded` job marks the run untested (neither red nor green).

NO FORTNIGHT IS LOST: a Code reports completion triggers this workflow (`workflow_run`), and that run is due exactly when
the newest run that either tested or yielded is one that yielded (catch_up_pending); an off-week run, which skipped every
leg, is passed over. A catch-up that meets another running Code reports run yields again and the chain goes on.
A hand dispatch is due, and yields too unless its `force` input is true; `workflow_run` is only ever a catch-up.

  order_yield.py <event> <YYYY-MM-DD> <force true|false>    env: GH_TOKEN, GITHUB_REPOSITORY, GITHUB_RUN_ID
Tested by scripts/ci/order_yield_test.py."""
from __future__ import annotations

import datetime
import os
import sys
from typing import Any, Callable, Iterable, List, Mapping, NamedTuple, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.dirname(HERE), os.path.join(os.path.dirname(HERE), "lib")]
import fortnightly  # noqa: E402
import mutation_yield  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from vcs import tool_github  # noqa: E402

WORKFLOW = "order-independence.yml"
LEG_PREFIX = "scala"  # a run whose scala leg did not skip tested; one whose legs all skipped was an off week
RECENT_RUNS = 10


class Plan(NamedTuple):
    due: bool
    yields: bool


def catch_up_pending(runs_jobs: Iterable[Sequence[Mapping[str, Any]]]) -> bool:
    """PURE. `runs_jobs` is the jobs of this workflow's earlier runs, newest first (read lazily). The newest run that
    yielded makes a catch-up pending; the newest that ran a leg (or is running one) settles that none is; off-week runs
    (every leg skipped) say nothing. None of either: nothing pending."""
    for jobs in runs_jobs:
        if any(j.get("name") == "yielded" and j.get("conclusion") == "success" for j in jobs):
            return True
        if any(str(j.get("name", "")).startswith(LEG_PREFIX) and j.get("conclusion") != "skipped" for j in jobs):
            return False
    return False


def decide(event: str, today: str, force: bool, reports_active: bool, catch_up: Callable[[], bool]) -> Plan:
    """PURE (catch_up is asked only for a workflow_run). A candidate run is the fortnight's, a hand dispatch, or a pending
    catch-up; it yields when Code reports is active unless forced."""
    if event == "workflow_run":
        candidate = catch_up()
    else:
        candidate = fortnightly.due(event, today) == "true"
    yields = candidate and reports_active and not force
    return Plan(candidate and not yields, yields)


def earlier_runs_jobs(github: tool_github.GitHub, repo: str, this_run: str) -> Iterable[List[Mapping[str, Any]]]:
    """The jobs of the workflow's earlier runs, newest first, each read only when asked for; none where gh fails."""
    listed = github.json(["run", "list", "--repo", repo, "--workflow", WORKFLOW, "--limit", str(RECENT_RUNS + 1),
                          "--json", "databaseId"], 60)
    for run in listed if isinstance(listed, list) else []:
        if str(run.get("databaseId")) == this_run:
            continue
        answer = github.json(["run", "view", str(run.get("databaseId")), "--repo", repo, "--json", "jobs"], 60)
        yield answer.get("jobs", []) if isinstance(answer, dict) else []


def main(argv: List[str], environment: Mapping[str, str], github: tool_github.GitHub) -> int:
    if len(argv) != 3 or argv[2] not in ("true", "false"):
        print("usage: order_yield.py <event> <YYYY-MM-DD> <force true|false>", file=sys.stderr)
        return 2
    event, today, force = argv[0], argv[1], argv[2] == "true"
    repo = environment.get("GITHUB_REPOSITORY", "pawelkrupinski/movies")
    edges = mutation_yield.live_edges(github, repo)
    try:
        plan = decide(event, today, force, mutation_yield.should_yield(edges.reports_runs(), edges.now()),
                      lambda: catch_up_pending(earlier_runs_jobs(github, repo, environment.get("GITHUB_RUN_ID", ""))))
    except ValueError:
        print(f"order_yield.py: {today!r} is not a YYYY-MM-DD date", file=sys.stderr)
        return 2
    print(f"due={str(plan.due).lower()}\nyield={str(plan.yields).lower()}")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ, tool_github.GitHub.here(Files(LocalDisk(), os.path.dirname(os.path.dirname(HERE))))))
