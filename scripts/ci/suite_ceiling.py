"""A SUITE STOPPED AT ITS CEILING, and what the runner says of it: a pure judgement over /proc's own text, reported by
`run_convergence_suite.py ceiling`. One of three:
  - THROTTLED CORES, an `::error::UNKNOWN:` line (a cause outside the code, as agentctl reads it): the cores' mean clock is
    under THROTTLED_MHZ. Identity model convergence #2258's US pass did a green pass's work on 4x the CPU at 608 MHz, steal
    and I/O pressure 0; the 103 green suite rows of #2253-#2258 ran at 2873-4561 MHz, the same CPU model among them.
  - UNDER LOAD, an infra verdict: the 15-minute load (the host's, other jobs' in it) is at or over the cores.
  - neither: the runner does not explain it, and the line says so rather than excuse a suite that got slower or waits.
Judged at the ceiling, never before the suite: a small country's row on throttled cores still ends in time, green."""
from __future__ import annotations

import dataclasses
import re
from typing import Optional, Tuple

THROTTLED_MHZ = 1500
CLOCK = re.compile(r"^cpu MHz\s*:\s*([\d.]+)", re.M)
MODEL = re.compile(r"^model name\s*:\s*(.+)", re.M)
CORE = re.compile(r"^processor\s*:", re.M)


@dataclasses.dataclass(frozen=True)
class Runner:
    """The runner as it stood at the ceiling; `mhz` is None where the kernel names no clock."""
    cores: int
    model: str
    mhz: Optional[float]
    load: str

    @property
    def said(self) -> str:
        clock = "an unread clock" if self.mhz is None else f"{self.mhz:.0f} MHz"
        return f"load {self.load} (1/5/15 min) on {self.cores} cores of {self.model} at {clock}"


def runner_of(cpuinfo: str, loadavg: str) -> Runner:
    clocks = [float(mhz) for mhz in CLOCK.findall(cpuinfo)]
    model = MODEL.search(cpuinfo)
    return Runner(len(CORE.findall(cpuinfo)), model.group(1).strip() if model else "unknown model",
                  sum(clocks) / len(clocks) if clocks else None, " / ".join(loadavg.split()[:3]))


def judge(leg: str, limit_minutes: int, runner: Runner) -> Tuple[str, str]:
    """(the leg's verdict line, the ::error annotation) of a suite stopped at its ceiling on this runner."""
    ceiling = f"{limit_minutes}-min suite ceiling"
    reached = f"{leg} reached its {limit_minutes}-minute suite ceiling; {runner.said}"
    if runner.mhz is not None and runner.mhz < THROTTLED_MHZ:
        why = f"UNKNOWN: runner's cores throttled to {runner.mhz:.0f} MHz, {ceiling}"
        return why, (f"::error::UNKNOWN: the runner's cores are throttled ({runner.mhz:.0f} MHz, under "
                     f"{THROTTLED_MHZ}): {reached} -- the runner, not the code, ran the suite out of time")
    if float(runner.load.split()[-1]) >= runner.cores:
        return (f"timed out under load: {ceiling}, {runner.said}",
                f"::error title={leg} timed out under load::{reached} -- an infra verdict, not a test failure: "
                "rerun it when the runner is not contended")
    return (f"timed out, not explained by the runner: {ceiling}, {runner.said}",
            f"::error title={leg} timed out::{reached} -- neither contention nor a throttled clock explains it: "
            "compare its phase lines (`done in ...s, cpu ...s`) with a green row's")
