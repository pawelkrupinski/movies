"""THE VALUES of scripts/coupling_report.py: which sbt task a markdown command runs and the split-check's arguments. No IO here."""
from __future__ import annotations

import os
from typing import List, Sequence, Tuple


def asks_task_markdown(simulate: str, slack: bool) -> bool:
    """Whether the run is a simulation or the exemption slack: a task whose markdown is the answer, no ratchet check."""
    return bool(simulate) or slack


def sbt_succeeded(status: int, wrote: bool) -> bool:
    """An sbt task succeeded when it exited 0 and left its output file with content."""
    return status == 0 and wrote


def ratchet_recorded(status: int) -> bool:
    """The ratchet's exit says its update ran: 0, or 1 (rises recorded and said): the companion files are still written."""
    return status in (0, 1)


def markdown_task(simulate: str, out: str) -> Tuple[str, str]:
    """(the markdown file, the sbt task writing it): the simulation of <simulate>'s moves, else the exemption slack."""
    if simulate:
        md = os.path.join(out, "simulation.md")
        return md, f"couplingSimulate {simulate} {md}"
    md = os.path.join(out, "slack.md")
    return md, f"couplingExemptionSlack {md}"


def split_check_args(rows: str, fanouts: str, split: str, pieces: Sequence[str], base: str) -> List[str]:
    into = [word for piece in pieces for word in ("--into", piece)]
    base_args = ["--base", base] if base else []
    return ["split-check", "--current", rows, "--fanouts", fanouts, "--split", split, *into, *base_args]
