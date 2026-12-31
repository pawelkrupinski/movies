# Purpose: The rule by which the per-landing mutation pass yields the measure lane to a running Code reports run
"""THE YIELD RULE (the owner, 2026-12-31): see scripts/mutation_changed.py plan. The pure decision; the GitHub reads live in mutation_changed.py."""
from __future__ import annotations

import datetime
from typing import Any, Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence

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
