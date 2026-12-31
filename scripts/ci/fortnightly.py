#!/usr/bin/env python3
# Purpose: Whether a fortnightly workflow's scheduled run is due this week (every other week from its anchor Monday)
"""WHETHER A FORTNIGHTLY WORKFLOW'S RUN IS DUE: `true` or `false` for its plan job.

A cron cannot say "every other week" (a day-of-month field is ORed with the day of week, not ANDed), so the workflow keeps
its weekly cron -- which the external scheduler (infra/nix/files/scheduled_dispatch.py) dispatches as
`repository_dispatch` -- and its plan job asks this on every scheduled run. Due on the weeks an even number of whole weeks
after ANCHOR (Monday 2026-12-28, Order independence's last weekly run), counted in days, never by ISO week number: 2026
has a week 53, and an odd/even ISO week rule would run weeks 53 and 1 back to back or skip four weeks. A run arriving
late into its week (GitHub's schedule comes hours late) keeps its week's answer. Any other event (a hand dispatch) is
always due. The date is the run's own UTC date, read once by the caller.

  fortnightly.py <event name> <YYYY-MM-DD>   prints `true` or `false`; exits 2 on a missing argument or a bad date.
Tested by scripts/ci/fortnightly_test.py."""
from __future__ import annotations

import datetime
import sys
from typing import List

ANCHOR = datetime.date(2026, 12, 28)
SCHEDULED = ("schedule", "repository_dispatch")


def due(event: str, day: str) -> str:
    """PURE. `true` when a run of `event` on `day` is due; a ValueError for a day that is not a date."""
    if event not in SCHEDULED:
        return "true"
    weeks = (datetime.date.fromisoformat(day) - ANCHOR).days // 7
    return "true" if weeks % 2 == 0 else "false"


def main(argv: List[str]) -> int:
    if len(argv) != 2:
        print("usage: fortnightly.py <event name> <YYYY-MM-DD>", file=sys.stderr)
        return 2
    try:
        print(due(argv[0], argv[1]))
    except ValueError:
        print(f"fortnightly.py: {argv[1]!r} is not a YYYY-MM-DD date", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
