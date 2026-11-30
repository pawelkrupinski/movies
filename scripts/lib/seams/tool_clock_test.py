#!/usr/bin/env python3
"""tool_clock.py: ONE contract suite run against the system clock and the manual one -- a sleep moves both readings on
by at least its length, and the monotonic reading never goes back -- beside the manual clock's own rules."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from seams.tool_clock import Clock, ManualClock, SystemClock  # noqa: E402


class Contract:
    """Holds the suite out of unittest's discovery: only its subclasses run."""

    class ClockContract(unittest.TestCase):
        def clock(self) -> Clock:
            raise NotImplementedError

        def test_a_sleep_moves_the_monotonic_reading_on_by_at_least_its_length(self) -> None:
            clock = self.clock()
            before = clock.monotonic()
            clock.sleep(0.02)
            self.assertGreaterEqual(clock.monotonic() - before, 0.02)

        def test_a_sleep_moves_the_wall_reading_on(self) -> None:
            clock = self.clock()
            before = clock.wall()
            clock.sleep(0.02)
            self.assertGreater(clock.wall(), before)


class SystemClockTest(Contract.ClockContract):
    def clock(self) -> Clock:
        return SystemClock()


class ManualClockTest(Contract.ClockContract):
    def clock(self) -> Clock:
        return ManualClock()

    def test_it_stands_still_until_slept_and_records_every_wait(self) -> None:
        clock = ManualClock(monotonic=5.0)
        self.assertEqual(5.0, clock.monotonic())
        clock.sleep(3)
        clock.sleep(0)
        self.assertEqual([3, 0], clock.slept)
        self.assertEqual(8.0, clock.monotonic())


if __name__ == "__main__":
    unittest.main()
