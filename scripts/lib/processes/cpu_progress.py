"""WHETHER A PROCESS TREE USED CPU between two polls (pure; scripts/lib, stdlib only): the judgement the stall watchdogs share."""
from __future__ import annotations

from typing import Dict


def cpu_window(last: Dict[int, int], now: Dict[int, int]) -> int:
    """The centiseconds a tree used between two polls, as the polls can see them: what each process there at both grew by,
    a newborn's CPU at first sight, and an ended process's CPU at its last sample (scripts/lib/governor/cpu_meter.py's
    rule). The work of a step made of short children (the coupling ratchet's mutants: a python suite forking python and
    git all minute) is in children that start and end between polls, and `ps` never adds an exited child's CPU to its
    parent's; a `sleep 1` loop's children have none, so it still reads as idle."""
    grown = sum(max(0, used - last[pid]) for pid, used in now.items() if pid in last)
    born = sum(used for pid, used in now.items() if pid not in last)
    ended = sum(used for pid, used in last.items() if pid not in now)
    return grown + born + ended


def cpu_moved(last: Dict[int, int], now: Dict[int, int], need: int) -> bool:
    """Whether the tree used `need` centiseconds or more between the polls (`cpu_window`)."""
    return cpu_window(last, now) >= need
