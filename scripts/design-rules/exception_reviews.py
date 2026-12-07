"""THE EXCEPTION REVIEW'S VERDICTS, for the weekly list (the owner, 2026-12-07: agentctl has an agent judge each landed
escape, ACCEPT or REWORK): the list shows, under each escape, whether it was reviewed and the verdict. agentctl owns the
record (its store, on the server), so the list asks it -- `agentctl exception list --all --json`, one JSON list, a row per
reviewed commit:

  {"sha": FULL SHA, "review": ID, "verdict": "ACCEPT" | "REWORK" | null (no verdict yet), "by": WHO, "why": TEXT, "fix": TEXT}

No agentctl on the machine (a CI runner: the runner answers 127), a command that fails or JSON that does not parse is NO
REVIEWS: every escape reads "not reviewed", never an error (a report, never a gate)."""
from __future__ import annotations

import json
import os
import sys
from typing import Dict, Mapping, NamedTuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import tool_process  # noqa: E402

TIMEOUT = 60  # seconds: the call reads one store row set
WHY_SHOWN = 200
NOT_REVIEWED = "review: not reviewed"


class Review(NamedTuple):
    verdict: str  # ACCEPT, REWORK, or "" while the review has not decided it
    by: str
    why: str
    fix: str


def parse_reviews(text: str) -> Dict[str, Review]:
    """{full sha: Review} from agentctl's JSON; {} for anything that is not its list (pure)."""
    try:
        rows = json.loads(text)
    except ValueError:
        return {}
    if not isinstance(rows, list):
        return {}
    return {str(r["sha"]): Review(str(r.get("verdict") or ""), str(r.get("by") or ""), str(r.get("why") or ""), str(r.get("fix") or ""))
            for r in rows if isinstance(r, dict) and r.get("sha")}


def reviews_of(code: int, stdout: str) -> Dict[str, Review]:
    """What a finished `exception list` call says: its reviews, none when it failed (a missing agentctl is exit 127)."""
    return parse_reviews(stdout) if code == 0 else {}


def read_reviews(runner: tool_process.Runner, env: Mapping[str, str], agentctl: str) -> Dict[str, Review]:
    """The reviews agentctl holds ({} with no agentctl, a failing call or unreadable output)."""
    done = runner.capture(tool_process.Command([agentctl, "exception", "list", "--all", "--json"], env, timeout=TIMEOUT))
    return reviews_of(done.code, done.stdout)


def clipped(text: str) -> str:
    one = " ".join(text.split())
    return one if len(one) <= WHY_SHOWN else one[:WHY_SHOWN - 1] + "…"


def review_line(sha: str, reviews: Mapping[str, Review]) -> str:
    """The list's line for commit `sha`: its verdict, `pending` while its review has not decided it, else NOT_REVIEWED."""
    review = reviews.get(sha)
    if review is None:
        return NOT_REVIEWED
    if not review.verdict:
        return "review: pending (a reviewer has the batch)"
    fix = f"; fix: {clipped(review.fix)}" if review.fix else ""
    return f"review: {review.verdict} by {review.by or '?'} -- {clipped(review.why)}{fix}"


def agentctl_path(env: Mapping[str, str]) -> str:
    """The agentctl to ask: $AGENTCTL, else ~/bin/agentctl (a runner that cannot find it answers 127: no reviews)."""
    return env.get("AGENTCTL") or os.path.join(env.get("HOME", "."), "bin", "agentctl")
