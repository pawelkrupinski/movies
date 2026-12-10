"""run_convergence_suite.py's cases, on an in-memory disk and scripted processes (sbt, the memory guard, the sampler)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable, List, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_convergence_suite as rcs  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"RUNNER_TEMP": "/tmp/r", "SUITE_LABEL": "Poland convergence", "HEAP": "6g", "JVM_OPTIONS": "-J-Xss2m  -J-XX:+UseG1GC",
       "SUITE_COMMAND": "'worker/testOnly a.B' worker/fixtures", "PROFILE": "false", "RECORDING": "false", "GITHUB_OUTPUT": "/out"}
REASON = "/tmp/r/suite-memory-guard.txt"
HANG = "/tmp/r/suite-hang-guard.txt"


class Process:
    def __init__(self, pid: int, status: int = 0, on_wait: Callable[[], None] = lambda: None) -> None:
        self.pid, self.status, self.on_wait = pid, status, on_wait
        self.signals: List[int] = []

    def wait(self) -> int:
        self.on_wait()
        return self.status

    def poll(self) -> Optional[int]:
        return None

    def send_signal(self, sig: int) -> None:
        self.signals.append(sig)


class Fake:
    def __init__(self, suite_status: int = 0, guard_reason: str = "", hang_reason: str = "", stray: int = 0, **env: str) -> None:
        self.env, self.files = {**ENV, **env}, Files.in_memory()
        self.events: List[str] = []
        self.said: List[str] = []
        self.stray = stray
        self.guard, self.hang_guard = Process(2), Process(3)
        self.reasons = {REASON: guard_reason, HANG: hang_reason}
        self.sbt = Process(1, suite_status, self.write_reasons)
        self.started: List[Sequence[str]] = []

    def write_reasons(self) -> None:
        for path, why in self.reasons.items():
            if why:
                self.files.write_text(path, why)

    def run(self) -> int:
        fake = self

        class Machine:
            def run(self, argv: Sequence[str]) -> int:
                fake.events.append(os.path.basename(argv[0]) + (" " + argv[1] if len(argv) > 1 else ""))
                return fake.stray if argv[0].endswith("stop-stray-sbt.sh") else 0

            def sample_cpu(self, argv: Sequence[str]) -> Callable[[], None]:
                fake.events.append("sampler on")
                return lambda: fake.events.append("sampler off")

            def start_suite(self, argv: Sequence[str], log: str) -> rcs.Handle:
                fake.started.append(argv)
                fake.events.append("sbt")
                return fake.sbt

            def start_guard(self, argv: Sequence[str], label: str) -> rcs.Handle:
                fake.started.append(argv)
                fake.started.append([label])
                return fake.hang_guard if "hang guard" in label else fake.guard

            def clock(self) -> float:
                return 1234.9
        return rcs.run_suite(self.env, self.files, Machine(), self.said.append)


class CommandTest(unittest.TestCase):
    def test_the_heap_the_jvm_options_and_the_phases_commands_make_the_sbt_line(self) -> None:
        self.assertEqual(["sbt", "-J-Xmx6g", "-J-Xss2m", "-J-XX:+UseG1GC", "-J-Djdk.http.auth.tunneling.disabledSchemes=",
                          "worker/testOnly a.B", "worker/fixtures"], rcs.suite_command(ENV))

    def test_a_profiled_dispatch_records_a_flight_recording_before_the_tunnel_flag(self) -> None:
        line = rcs.suite_command({**ENV, "PROFILE": "true"})
        self.assertEqual(rcs.PROFILE_FLAGS, line[4:6])


class SuiteTest(unittest.TestCase):
    def test_a_green_suite_passes_after_the_tools_run_in_order(self) -> None:
        fake = Fake()
        self.assertEqual(0, fake.run())
        self.assertEqual(["rm -rf", "stop-stray-sbt.sh", "sampler on", "mongo-top.sh start", "sbt", "mongo-exec.sh du",
                          "mongo-top.sh report", "sampler off"], fake.events)
        self.assertEqual("1234\n", fake.files.read_text("/tmp/r/suite-started"))

    def test_the_guard_watches_the_sbt_and_writes_its_reason_beside_the_log(self) -> None:
        fake = Fake()
        fake.run()
        self.assertEqual([os.path.join(rcs.HERE, "memory-guard.sh"), "1", REASON, "convergence.log"], list(fake.started[1]))
        self.assertEqual(["Poland convergence memory guard"], list(fake.started[2]))

    def test_a_red_suite_is_the_steps_status(self) -> None:
        self.assertEqual(7, Fake(suite_status=7).run())

    def test_a_stray_sbt_that_cannot_be_ended_stops_the_step_before_the_suite(self) -> None:
        fake = Fake(stray=1)
        self.assertEqual(1, fake.run())
        self.assertNotIn("sbt", fake.events)

    def test_a_suite_the_guard_ended_fails_even_when_the_killed_tree_exited_zero(self) -> None:
        fake = Fake(guard_reason="MemAvailable 300 MB for 3 samples\n")
        self.assertEqual(1, fake.run())
        self.assertEqual(["::error::the Poland convergence suite was ended before the runner ran out of memory: "
                          "MemAvailable 300 MB for 3 samples"], fake.said)

    def test_the_hang_guard_watches_the_sbt_and_leaves_its_thread_dumps_with_the_diagnostics(self) -> None:
        fake = Fake()
        fake.run()
        self.assertEqual([sys.executable, os.path.join(rcs.HERE, "hang_guard.py"), "1", HANG, "target/convergence-diagnostics"],
                         list(fake.started[3]))

    def test_a_hung_suite_fails_saying_so(self) -> None:
        fake = Fake(hang_reason="HUNG, not slow\n")
        self.assertEqual(1, fake.run())
        self.assertEqual(["::error::the Poland convergence suite was ended: HUNG, not slow"], fake.said)
        self.assertEqual(([], 1), (fake.hang_guard.signals, len(fake.guard.signals)))

    def test_a_guard_that_ended_nothing_is_stopped_at_once(self) -> None:
        fake = Fake()
        fake.run()
        self.assertEqual((1, 1), (len(fake.guard.signals), len(fake.hang_guard.signals)))

    def test_a_guard_that_ended_the_tree_is_left_to_finish_its_kill_pass(self) -> None:
        fake = Fake(suite_status=137, guard_reason="why")
        fake.run()
        self.assertEqual([], fake.guard.signals)

    def test_a_recordings_red_suite_is_flagged_not_failed(self) -> None:
        fake = Fake(suite_status=1, RECORDING="true")
        self.assertEqual(0, fake.run())
        self.assertEqual("failed=true\n", fake.files.read_text("/out"))
        self.assertIn("::warning::the recording's suite failed (exit 1)", fake.said[0])

    def test_a_recordings_green_suite_flags_nothing(self) -> None:
        fake = Fake(RECORDING="true")
        self.assertEqual(0, fake.run())
        self.assertFalse(fake.files.exists("/out"))

    def test_the_mongo_report_is_printed_on_a_red_suite_and_the_sampler_always_stops(self) -> None:
        fake = Fake(suite_status=1)
        fake.run()
        self.assertEqual(["mongo-exec.sh du", "mongo-top.sh report", "sampler off"], fake.events[-3:])


if __name__ == "__main__":
    unittest.main()
