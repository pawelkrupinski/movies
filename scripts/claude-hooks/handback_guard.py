#!/usr/bin/env python3
# Purpose: Blocks a subagent's hand-back while its own `agentctl land` change is still queued, checking or pushing
"""Refuse a subagent's stop while the change it landed is still in the queue.

41.5 h of agent time in a month went to "bg wait: land" and 28.1 h to "poll: land", and lanes kept handing back before
their landing verdict, leaving the orchestrator to watch the change and clean up after it.

SubagentStop (.claude/settings.json): the event carries the subagent's `cwd`. The change an agent landed is an item of
agentctl's state.json (`changes`, each with its `id`, `worktree` and `state`). When one of those lies in the
stopping agent's worktree and is queued, checking, checked or pushing, the stop is BLOCKED (exit 2, the reason on
stderr): wait for the verdict, in the background (`agentctl wait run <id>` or `scripts/wait-for`), then hand back.

It never blocks forever. It ALLOWS the stop, saying why on stderr, when state.json is missing, unreadable or older than
STALE_STATE_SECONDS (agentctl is not ticking: no verdict will come), the change is older than MAX_CHANGE_SECONDS, or it
is `waiting` (main is red: the change lands by itself later, a lane must not sit hours on it). A broken guard allows.
`decide` is the pure judgement; reads go through scripts/lib's `Files` and `Clock`."""
from __future__ import annotations

import calendar
import json
import os
import re
import sys
import time
from dataclasses import dataclass
from typing import Any, Callable, List, Mapping, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "lib"))
from cli import hook_event  # noqa: E402
from seams import tool_clock, tool_files  # noqa: E402

BLOCKING_STATES = ("queued", "checking", "checked", "pushing")
MAX_CHANGE_SECONDS = 3 * 3600
STALE_STATE_SECONDS = 10 * 60
ADVICE = ("Wait for its verdict in the background (`~/bin/agentctl wait run {id}` or `scripts/wait-for`, "
          "run_in_background=true) and hand back with the LANDED / NOT LANDED line.")


@dataclass(frozen=True)
class Verdict:
    block: bool
    message: str


def inside(cwd: str, worktree: str) -> bool:
    root = worktree.rstrip("/")
    return bool(root) and (cwd == root or cwd.startswith(root + "/"))


def submitted_at(change: Mapping[str, Any]) -> Optional[float]:
    """When the change was submitted: its `entered_at` / `submitted_at` when the row has one, else the UTC stamp its id
    starts with (`20261209-143924-movies-...`, which is all the state.json snapshot's rows carry)."""
    for key in ("entered_at", "submitted_at"):
        if isinstance(change.get(key), (int, float)):
            return float(change[key])
    match = re.match(r"(\d{8})-(\d{6})-", str(change.get("id") or ""))
    if not match:
        return None
    try:
        return float(calendar.timegm(time.strptime(match.group(1) + match.group(2), "%Y%m%d%H%M%S")))
    except ValueError:
        return None


def own_changes(changes: Sequence[Mapping[str, Any]], cwd: str, resolve: Callable[[str], str]) -> List[Mapping[str, Any]]:
    """The changes whose worktree holds `cwd`, both resolved (~/projects/wt is a link to the no-log volume)."""
    here = resolve(cwd)
    return [c for c in changes if isinstance(c.get("worktree"), str) and inside(here, resolve(c["worktree"]))]


def open_change_verdict(change: Mapping[str, Any], now: float) -> Verdict:
    """The verdict for one open change of this worktree: block, unless it is past the bound."""
    when = submitted_at(change)
    if when is not None and now - when > MAX_CHANGE_SECONDS:
        return Verdict(False, f"change {change.get('id')} is over 3 h old: allowing the stop")
    return Verdict(True, f"your change {change.get('id')} is still {change.get('state')}. " + ADVICE.format(id=change.get("id")))


def decide(state: Optional[Mapping[str, Any]], cwd: str, now: float,
           resolve: Callable[[str], str] = lambda path: path) -> Verdict:
    """Block only a change in `cwd`'s worktree that is open, recent and tracked by a live agentctl."""
    if state is None:
        return Verdict(False, "agentctl's state is unreadable: allowing the stop")
    if now - float(state.get("tick_at") or 0) > STALE_STATE_SECONDS:
        return Verdict(False, "agentctl has not ticked for over 10 min: no verdict will come, allowing the stop")
    changes = state.get("changes")
    mine = own_changes(changes if isinstance(changes, list) else [], cwd, resolve)
    for change in mine:
        if change.get("state") in BLOCKING_STATES:
            return open_change_verdict(change, now)
    waiting = [c for c in mine if c.get("state") == "waiting"]
    if waiting:
        return Verdict(False, f"change {waiting[0].get('id')} waits on a red main and lands by itself: allowing the stop")
    return Verdict(False, "")


def read_state(files: tool_files.Files, path: str) -> Optional[Mapping[str, Any]]:
    try:
        state = json.loads(files.read_text(path))
    except (OSError, ValueError):
        return None
    return state if isinstance(state, dict) else None


def main() -> int:
    try:
        event = hook_event.read_event()
        cwd = event.get("cwd")
        if not isinstance(cwd, str) or not cwd:
            return 0
        state_path = os.environ.get("AGENTCTL_STATE_FILE") or os.path.expanduser("~/.cache/agentctl/state.json")
        verdict = decide(read_state(tool_files.Files.here(), state_path), cwd.rstrip("/"), tool_clock.SystemClock().wall(), os.path.realpath)
    except Exception:  # a broken guard must not wedge every session
        return 0
    if verdict.message:
        print(f"handback-guard: {verdict.message}", file=sys.stderr)
    return 2 if verdict.block else 0


if __name__ == "__main__":
    sys.exit(main())
