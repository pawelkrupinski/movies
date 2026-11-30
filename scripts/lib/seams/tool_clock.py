"""THE CLOCK, INJECTED (scripts/lib; CLAUDE.md, "Design rules": the clock is an injected effect): a poll or wait loop
reads the time and waits through the `Clock` its composition root hands it -- `SystemClock()` in a tool's `main`,
`ManualClock()` in a unit test (its `sleep` moves the time on at once, so a loop that waits minutes runs in no time)
-- never `time.monotonic` / `time.time` / `time.sleep` itself. One contract suite (tool_clock_test.py) holds both.

  clock.monotonic() -> float   seconds for deadlines and durations; never goes back
  clock.wall() -> float        seconds since the epoch, for a log line or a stamp
  clock.sleep(seconds)         waits that long (a ManualClock moves both readings on instead)

A loop reads the clock ONCE per iteration (`now = clock.monotonic()`) and decides from that value."""
from __future__ import annotations

import time
from typing import Protocol


class Clock(Protocol):
    def monotonic(self) -> float: ...

    def wall(self) -> float: ...

    def sleep(self, seconds: float) -> None: ...


class SystemClock:
    """The real clock."""

    def monotonic(self) -> float:
        return time.monotonic()

    def wall(self) -> float:
        return time.time()

    def sleep(self, seconds: float) -> None:
        time.sleep(seconds)


class ManualClock:
    """Time that only a `sleep` (or `advance`) moves; every wait is recorded in `slept`."""

    def __init__(self, monotonic: float = 0.0, wall: float = 0.0) -> None:
        self.now, self.epoch = monotonic, wall
        self.slept: "list[float]" = []

    def monotonic(self) -> float:
        return self.now

    def wall(self) -> float:
        return self.epoch

    def advance(self, seconds: float) -> None:
        self.now += seconds
        self.epoch += seconds

    def sleep(self, seconds: float) -> None:
        self.slept.append(seconds)
        self.advance(max(0.0, seconds))
