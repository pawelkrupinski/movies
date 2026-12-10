"""hang_guard.py's cases: a scripted process tree on a manual clock and an in-memory disk, and a real process tree ended."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import hang_guard  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402

MINUTE = 60.0
DUMP = ('#3 "main" WAITING\n    at java.base/java.lang.Thread.sleep(Thread.java:1)\n\n'
        '#34 "rt-slug-probe-1" virtual WAITING\n    at java.base/java.util.concurrent.CountDownLatch.await(C.java:2)\n'
        '    at tools.concurrent.SerialRunner.run(SerialRunner.scala:34)\n')


class ScriptedSuite:
    """Uses `cores` (by the minute) until `lasts` minutes have passed."""

    def __init__(self, clock: ManualClock, files: Files, cores: Callable[[float], float], lasts: float) -> None:
        self.clock, self.files, self.cores, self.lasts = clock, files, cores, lasts
        self.events: List[str] = []

    def alive(self) -> bool:
        return self.clock.monotonic() < self.lasts * MINUTE

    def cpu_centis(self) -> int:
        return round(sum(self.cores(minute) * 6000 for minute in range(int(self.clock.monotonic() / MINUTE))))

    def dump_threads(self, directory: str) -> List[str]:
        self.events.append("dump")
        self.files.write_text("/d/threads-7.txt", DUMP)
        return ["/d/threads-7.txt"]

    def end(self) -> None:
        self.events.append("end")


class HangGuardTest(unittest.TestCase):
    def setUp(self) -> None:
        self.clock, self.files = ManualClock(), Files.in_memory()
        self.said: List[str] = []

    def guard(self, cores: Callable[[float], float], lasts: float = 300) -> ScriptedSuite:
        suite = ScriptedSuite(self.clock, self.files, cores, lasts)
        hang_guard.guard(suite, self.files, self.clock, "/reason", "/d", self.said.append)
        return suite

    def test_a_suite_deadlocked_after_14_minutes_is_ended_20_minutes_later_its_threads_first(self) -> None:
        suite = self.guard(lambda minute: 4.0 if minute < 14 else 0.004)
        self.assertEqual(["dump", "end"], suite.events)
        self.assertEqual(34 * MINUTE, self.clock.monotonic())
        self.assertIn("HUNG, not slow", self.files.read_text("/reason"))

    def test_the_log_shows_the_threads_in_our_code_only(self) -> None:
        self.guard(lambda minute: 0.0)
        self.assertEqual("hang guard: /d/threads-7.txt: 1 thread(s) in our code, 1 shown", self.said[0])
        self.assertIn("rt-slug-probe-1", self.said[1])
        self.assertNotIn('"main"', "".join(self.said))

    def test_a_suite_waiting_19_minutes_at_a_time_is_left_alone(self) -> None:
        self.assertEqual([], self.guard(lambda minute: 1.0 if minute % 20 == 0 else 0.0).events)
        self.assertFalse(self.files.exists("/reason"))

    def test_a_slow_suite_that_keeps_working_is_left_alone(self) -> None:
        self.assertEqual([], self.guard(lambda minute: 0.05).events)

    def test_a_child_that_ended_is_activity(self) -> None:
        self.assertFalse(hang_guard.hung([(0.0, 5000), (1200.0, 10)]))

    def test_only_the_trees_jvms_are_asked_for_their_threads(self) -> None:
        self.assertEqual({"7": "/d/threads-7.txt"}, hang_guard.dump_targets([1, 7], "7 sbt-launch.jar\n9 jdk.jcmd/JCmd -l\n", "/d"))

    def test_the_guard_ends_with_a_suite_that_finished(self) -> None:
        self.assertEqual([], self.guard(lambda minute: 0.0, lasts=5).events)
        self.assertEqual(5 * MINUTE, self.clock.monotonic())


class ProcessTreeTest(unittest.TestCase):
    def test_the_whole_tree_is_ended(self) -> None:
        shell = machine.spawn(["bash", "-c", "sleep 300 > /dev/null & echo $!; wait"], machine.Ran(out=machine.PIPE))
        assert shell.stdout is not None
        with shell.stdout:
            child = int(shell.stdout.readline())
        tree = hang_guard.ProcessTree(shell.pid, ManualClock())
        self.assertTrue(tree.alive())
        tree.end()
        self.assertNotEqual(0, shell.wait(timeout=60))
        self.assertTrue(machine.any_gone([child]))


if __name__ == "__main__":
    unittest.main()
