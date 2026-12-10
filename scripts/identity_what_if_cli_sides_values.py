"""The pure decisions of identity_what_if_cli_sides.py: which kept snapshot directory is whole, which is the freshest within
the window, the live-ask counts of an answers line, and what a run does at each poll of a side's lock."""
from __future__ import annotations

import datetime
import enum
import re
from typing import Collection, Mapping, Optional, Tuple


def is_complete(files: Collection[str], final: bool) -> bool:
    """Whether a side's directory holds what the run reads: prod.tsv, and final.tsv when `final` is asked."""
    return "prod.tsv" in files and (not final or "final.tsv" in files)


def freshest(kept: Mapping[str, Collection[str]], final: bool, now: datetime.datetime,
             window: datetime.timedelta) -> str:
    """The newest snapshot of `kept` (directory name -> the files in it) that is whole and within `window`, else ""."""
    fresh = [name for name, files in kept.items() if is_complete(files, final) and within(name, now, window)]
    return max(fresh) if fresh else ""


def within(name: str, now: datetime.datetime, window: datetime.timedelta) -> bool:
    """Whether the snapshot directory `name` is a moment within `window` of now (a `.part` or `.lock` is none)."""
    try:
        moment: Optional[datetime.datetime] = datetime.datetime.fromisoformat(name.replace("Z", "+00:00"))
    except ValueError:
        return False
    return moment.tzinfo is not None and now - moment <= window


def matched(pattern: str, text: str) -> int:
    """sed -nE 's/<pattern>/\\1/p' over the first line it matches, 0 when none does."""
    for line in text.split("\n"):
        m = re.match(pattern, line)
        if m:
            return int(m.group(1))
    return 0


class LockStep(enum.Enum):
    BREAK = "break the dead holder's lock"
    GIVE_UP = "the wait is over"
    SAY_AND_WAIT = "say it waits, then wait"
    WAIT = "wait"


def lock_step(holder_dead: bool, waited: float, wait_bound: float, said: bool) -> Tuple[LockStep, bool]:
    """What a run does at a poll of a lock it did not make, and whether it has said it waits afterwards."""
    if holder_dead:
        return LockStep.BREAK, said
    if waited >= wait_bound:
        return LockStep.GIVE_UP, said
    return (LockStep.WAIT, True) if said else (LockStep.SAY_AND_WAIT, True)
