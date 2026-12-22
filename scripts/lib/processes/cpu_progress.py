"""WHETHER A PROCESS TREE USED CPU between two polls (pure; scripts/lib, stdlib only): the judgement the stall watchdogs share."""
from __future__ import annotations

from typing import Dict


def cpu_moved(last: Dict[int, int], now: Dict[int, int], need: int) -> bool:
    """Whether the processes there at both polls used `need` centiseconds between them. Per process, never the sum of
    the live ones: a worker that ended took its CPU out of that sum, and a step made of short workers replacing one
    another (the coupling ratchet's mutants, each ~30 s of mostly waiting on git) read as no CPU for minutes."""
    return sum(max(0, used - last[pid]) for pid, used in now.items() if pid in last) >= need
