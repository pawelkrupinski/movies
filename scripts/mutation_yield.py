# Purpose: The one rule by which work on the movies-measure lane (the per-landing mutation pass, Order independence) yields to a running Code reports run
"""THE YIELD RULE (the owner, 2026-12-31): the pure decision and its GitHub reads, shared by scripts/mutation_changed.py plan and scripts/ci/order_yield.py."""
from __future__ import annotations

import datetime
from typing import Any, Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence

from seams.tool_clock import SystemClock
from vcs import tool_github

REPORTS_WORKFLOW = "code-reports.yml"

Runs = Callable[[], Optional[List[Dict[str, Any]]]]


YIELD_STATUSES = ("queued", "in_progress", "waiting", "pending", "requested")
YIELD_MAX_AGE = datetime.timedelta(hours=48)  # a full run older than this holds nothing back (it ran 35 h and kept going)


def should_yield(reports_runs: Optional[Sequence[Mapping[str, Any]]], now: datetime.datetime) -> bool:
    """THE YIELD RULE (the owner, 2026-12-31): the per-landing pass leaves the measure lane to a Code reports run that is
    queued or running and younger than YIELD_MAX_AGE; its range is then covered by the next pass (newest_covered skips a
    yielded run, and Code reports' completion triggers one). Unknown (gh failed) never yields."""
    def young(run: Mapping[str, Any]) -> bool:
        created = datetime.datetime.fromisoformat(str(run.get("createdAt", "")).replace("Z", "+00:00"))
        return now - created < YIELD_MAX_AGE
    return any(r.get("status") in YIELD_STATUSES and young(r) for r in reports_runs or () if r.get("createdAt"))


class Edges(NamedTuple):
    """What the plan asks of GitHub and the clock beyond its own runs: Code reports' runs, whether a run yielded, now."""
    reports_runs: Runs
    yielded: Callable[[Mapping[str, Any]], bool]
    now: Callable[[], datetime.datetime]


def reports_runs(github: tool_github.GitHub, repo: str) -> Optional[List[Dict[str, Any]]]:
    """The newest Code reports runs (any branch: a dispatch holds the lane too); None when gh could not list them."""
    answer = github.json(["run", "list", "--repo", repo, "--workflow", REPORTS_WORKFLOW, "--limit", "10",
                          "--json", "status,createdAt"], 60)
    return answer if isinstance(answer, list) else None


def run_yielded(github: tool_github.GitHub, repo: str, run: Mapping[str, Any]) -> bool:
    """Whether the run's `yielded` job ran: it left its range to the next pass."""
    answer = github.json(["run", "view", str(run.get("databaseId")), "--repo", repo, "--json", "jobs"], 60)
    jobs = answer.get("jobs", []) if isinstance(answer, dict) else []
    return any(j.get("name") == "yielded" and j.get("conclusion") == "success" for j in jobs)


def live_edges(github: tool_github.GitHub, repo: str) -> Edges:
    """The plan's real reads: Code reports' runs and a run's jobs from GitHub, the wall clock."""
    return Edges(lambda: reports_runs(github, repo), lambda run: run_yielded(github, repo, run),
                 lambda: datetime.datetime.fromtimestamp(SystemClock().wall(), datetime.timezone.utc))
