"""The checks side by side (pre_push_streams and pre_push_checks.run_checks): which stream each selected check runs in, that the streams overlap in time, that a
failure in any stream refuses and is named, that the held streams are said whole in order, that only the script self-tests get
the tree check off, and that PREPUSH_SERIAL runs them in turn. Real `sh` processes of a few tenths of a second stand for the checks.
Run: python3 scripts/lib/pre_push_hook/pre_push_streams_test.py"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest
from typing import Dict, List, Optional

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook import pre_push_checks as checks  # noqa: E402
from pre_push_hook import pre_push_streams as streams  # noqa: E402
from pre_push_hook.plan.pre_push_repo import Recorded  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

PAUSE = 0.2


class Scripted:
    """The starter: each check a shell script (default: a pause, then success), its output a line naming it."""
    state: dict = {}

    def __init__(self, scripts: Dict[str, str], raising: Optional[Dict[str, BaseException]] = None) -> None:
        self.scripts, self.raising = scripts, raising or {}
        self.environments = {}  # type: Dict[str, Optional[dict]]
        self.stopped = False

    def begin(self, check: str, env: Optional[dict] = None,
              output: Optional[str] = None) -> "Optional[subprocess.Popen[bytes]]":
        if check in self.raising:
            raise self.raising[check]
        self.environments[check] = env
        script = self.scripts.get(check, f"sleep {PAUSE}")
        text = f'{{ echo "output of {check}"; {script}; }} > "$0" 2>&1' if output else script
        return machine.spawn(["sh", "-c", text, output or ""])

    def stop_all(self) -> None:
        self.stopped = True


class StreamsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.marks = tempfile.mkdtemp()  # the loop's temp dir, and where scripted checks leave their marks
        self.addCleanup(shutil.rmtree, self.marks)
        self.addCleanup(self.stream_threads_ended)  # runs first: a stream outliving its test would write into a removed directory

    @staticmethod
    def stream_threads_ended() -> None:
        for thread in threading.enumerate():
            if thread.name.startswith("checks-"):
                thread.join()

    def loop(self, scripts: Optional[Dict[str, str]] = None, raising: Optional[Dict[str, BaseException]] = None) -> checks.Loop:
        tmp = self.marks
        return checks.Loop(Scripted(scripts or {}, raising), Recorded(), Files(LocalDisk(), tmp), tmp, {}, tmp, "stall-watch", "1200")

    def texts(self, loop: checks.Loop) -> List[str]:
        return [text for _, text, _ in loop.say.lines]  # type: ignore[attr-defined]

    def test_the_jvm_checks_the_script_tests_and_the_rest_are_three_streams_in_the_selections_order(self) -> None:
        self.assertEqual([["concepts", "sbt", "identity"], ["pyquality", "nosync"], ["scripttests"]],
                         streams.streams_of(["pyquality", "concepts", "nosync", "scripttests", "sbt", "identity"]))

    def test_without_a_jvm_check_the_light_ones_keep_the_terminal_and_one_kind_of_check_is_one_stream(self) -> None:
        self.assertEqual([["pyquality"], ["scripttests"]], streams.streams_of(["pyquality", "scripttests"]))
        self.assertEqual([["sbt"]], streams.streams_of(["sbt"]))
        self.assertEqual([], streams.streams_of([]))

    def test_one_stream_or_a_serial_run_is_no_side_by_side(self) -> None:
        self.assertEqual([], streams.side_by_side(["sbt", "identity"], False))
        self.assertEqual([], streams.side_by_side(["sbt", "scripttests"], True))
        self.assertEqual([["sbt"], ["scripttests"]], streams.side_by_side(["sbt", "scripttests"], False))

    def test_the_streams_overlap_each_check_waiting_for_the_others_to_have_started(self) -> None:
        """A rendezvous, not a stopwatch: every check marks its start and then waits (to a deadline) for the other two's marks,
        so it fails unless the three ran at the same time."""
        loop = self.loop({name: self.rendezvous(name) for name in ("sbt", "pyquality", "scripttests")})
        checks.run_checks(loop, ["sbt", "pyquality", "scripttests"], [], False)
        self.assertEqual([], loop.failed)

    def rendezvous(self, name: str) -> str:
        marks = f"{self.marks}/{name}"
        return (f'touch "{marks}"; for i in $(seq 200); do [ -e "{self.marks}/sbt" ] && [ -e "{self.marks}/pyquality" ] '
                f'&& [ -e "{self.marks}/scripttests" ] && exit 0; sleep 0.05; done; exit 9')

    def test_the_held_streams_are_said_whole_after_the_first_in_stream_order_each_with_its_own_duration(self) -> None:
        loop = self.loop()
        checks.run_checks(loop, ["pyquality", "sbt", "scripttests"], [], False)
        said = [t.strip() for t in self.texts(loop) if " ok (" in t or t.startswith("output of")]
        self.assertEqual(["sbt ok (0s)", "output of pyquality", "pyquality ok (0s)", "output of scripttests", "scripttests ok (0s)"],
                         [t.replace("(1s)", "(0s)") for t in said])

    def test_a_failure_in_a_held_stream_refuses_and_names_it_and_the_other_checks_still_run(self) -> None:
        loop = self.loop({"scripttests": "exit 1", "sbt": "sleep 0.2"})
        checks.run_checks(loop, ["sbt", "pyquality", "scripttests"], [], False)
        self.assertEqual(["scripttests"], loop.failed)
        self.assertIn("scripttests FAILED (0s)", self.texts(loop))
        self.assertIn("pyquality ok (0s)", self.texts(loop))

    def test_a_failure_in_the_first_stream_is_named_beside_a_held_one_that_passed(self) -> None:
        loop = self.loop({"sbt": "exit 3"})
        checks.run_checks(loop, ["sbt", "scripttests"], [], False)
        self.assertEqual(["sbt"], loop.failed)

    def test_only_the_script_tests_get_the_tree_check_off(self) -> None:
        loop = self.loop()
        checks.run_checks(loop, ["sbt", "pyquality", "scripttests"], [], False)
        seen = {check: (env or {}).get("RUN_SCRIPT_TESTS_TREE_CHECK") for check, env in loop.checks.environments.items()}  # type: ignore[attr-defined]
        self.assertIsNone(seen["sbt"])
        self.assertEqual("0", seen["scripttests"])
        self.assertIsNone(seen["pyquality"])

    def test_serial_runs_the_checks_in_turn_with_the_terminal_and_no_tree_check_change(self) -> None:
        """Each check marks its start and end in one file: in turn, no start comes before the check ahead of it has ended."""
        journal = f"{self.marks}/journal"
        loop = self.loop({name: f'echo "start {name}" >> "{journal}"; sleep 0.1; echo "end {name}" >> "{journal}"'
                          for name in ("sbt", "pyquality", "scripttests")})
        checks.run_checks(loop, ["sbt", "pyquality", "scripttests"], [], True)
        self.assertEqual(["start sbt", "end sbt", "start pyquality", "end pyquality", "start scripttests", "end scripttests"],
                         open(journal).read().split("\n")[:-1])
        self.assertEqual(["sbt ok (0s)", "pyquality ok (0s)", "scripttests ok (0s)"],
                         [t.replace("(1s)", "(0s)") for t in self.texts(loop) if " ok (" in t])
        self.assertTrue(all(env is None or "RUN_SCRIPT_TESTS_TREE_CHECK" not in env
                            for env in loop.checks.environments.values()))  # type: ignore[attr-defined]

    def test_a_skipped_check_is_said_in_its_stream_and_not_started(self) -> None:
        loop = self.loop()
        checks.run_checks(loop, ["sbt", "scripttests"], ["scripttests"], False)
        self.assertIn("scripttests SKIPPED (PREPUSH_SKIP)", self.texts(loop))
        self.assertNotIn("scripttests", loop.checks.environments)  # type: ignore[attr-defined]

    def test_a_crashing_stream_fails_its_checks_and_says_so(self) -> None:
        loop = self.loop(raising={"scripttests": RuntimeError("no fork")})
        checks.run_checks(loop, ["sbt", "scripttests"], [], False)
        self.assertEqual(["scripttests"], loop.failed)
        self.assertTrue(any("the stream crashed" in t for t in self.texts(loop)))

    def test_the_first_stream_ending_in_an_exception_stops_every_check_started(self) -> None:
        loop = self.loop(raising={"sbt": KeyboardInterrupt()})
        with self.assertRaises(KeyboardInterrupt):
            checks.run_checks(loop, ["sbt", "scripttests"], [], False)
        self.assertTrue(loop.checks.stopped)  # type: ignore[attr-defined]


if __name__ == "__main__":
    unittest.main()
