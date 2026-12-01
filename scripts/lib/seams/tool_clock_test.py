#!/usr/bin/env python3
"""tool_clock.py: ONE contract suite run against the system clock and the manual one -- the monotonic reading never goes
back and a wait of nothing returns, with no real wait in a test -- beside the manual clock's own rules."""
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

        def test_the_monotonic_reading_never_goes_back(self) -> None:
            clock = self.clock()
            first = clock.monotonic()
            self.assertGreaterEqual(clock.monotonic(), first)

        def test_a_wait_of_nothing_returns_and_the_readings_do_not_go_back(self) -> None:
            clock = self.clock()
            monotonic, wall = clock.monotonic(), clock.wall()
            clock.sleep(0)
            self.assertGreaterEqual(clock.monotonic(), monotonic)
            self.assertGreater(clock.wall() + 1, wall)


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
        self.assertEqual(3.0, clock.wall())


if __name__ == "__main__":
    unittest.main()
