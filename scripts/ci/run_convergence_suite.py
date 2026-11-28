#!/usr/bin/env python3
"""RUN A CONVERGENCE LEG'S SUITE (.github/workflows/country-convergence-leg.yml, "Run the <country> <phase> suite"; a `run:` block
until 2026-11-28, after its `. scripts/ci/bounded-step.sh`). The sbt is the build's only writer: a JVM a timed-out step (the fill, a
capture) left compiling into the same target/ makes zinc's class files and analysis disagree, and the compile fails on members the
sources have (run #1880), so scripts/ci/stop-stray-sbt.sh runs first. Never a retry: whatever fails after this is the code's.
The sbt's output is teed to convergence.log, with the runner's whole CPU beside the phase log's JVM-only number (cpu-sampler.sh)
and the collections Mongo's share of it goes to (mongo-top.sh).

THE MEMORY GUARD (scripts/ci/memory-guard.sh) ends the suite's process tree before the runner runs out of memory, and the step fails
naming why. A US order row's runner starved 49 minutes in instead -- "lost communication with the server", the step's timeout
never firing, the job's whole log gone (Identity model convergence #1262; US rows peak at 12-14 GB of 16).

What the leg left in Mongo -- the size a RAM-backed mongod would have to hold, and where its time went -- is printed on a red suite
too, which is when it is read. A RECORDING's red suite is not the leg's: `failed=true` goes to $GITHUB_OUTPUT with a warning and the
step passes (no verdict over live fallbacks; Verify scrape recording judges the code on this recording). The step writes when it
started to $RUNNER_TEMP/suite-started, for "Say whether the suite ran out of time".

  run_convergence_suite.py      env: SUITE_COMMAND (the sbt commands, shell-quoted), SUITE_LABEL ("<country> <phase>"), HEAP, JVM_OPTIONS,
                                PROFILE, RECORDING, RUNNER_TEMP, GITHUB_OUTPUT"""
from __future__ import annotations

import os
import shlex
import signal
import subprocess
import sys
from typing import Callable, List, Mapping, Optional, Protocol, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

PROFILE_FLAGS = ["-J-XX:StartFlightRecording=filename=convergence.jfr,settings=profile,dumponexit=true",
                 "-J-XX:FlightRecorderOptions=stackdepth=1024"]
LOG = "convergence.log"


class Handle(Protocol):
    pid: int

    def wait(self) -> int: ...

    def poll(self) -> Optional[int]: ...

    def send_signal(self, sig: int) -> None: ...


class Machine(Protocol):
    """What the step touches: processes (a command's status, the CPU sampler, the teed suite, the guard) and the clock."""

    def run(self, argv: Sequence[str]) -> int: ...

    def sample_cpu(self, argv: Sequence[str]) -> Callable[[], None]: ...

    def start_suite(self, argv: Sequence[str], log: str) -> Handle: ...

    def start_guard(self, argv: Sequence[str], label: str) -> Handle: ...

    def clock(self) -> float: ...


def suite_command(env: Mapping[str, str]) -> List[str]:
    profile = PROFILE_FLAGS if env.get("PROFILE") == "true" else []
    return ["sbt", f"-J-Xmx{env['HEAP']}", *env.get("JVM_OPTIONS", "").split(), *profile,
            "-J-Djdk.http.auth.tunneling.disabledSchemes=", *shlex.split(env["SUITE_COMMAND"])]


def stop_guard(guard: Handle, reason_written: bool) -> None:
    """An idle guard is stopped now, not a sample later; one ending the tree (its reason written) finishes its KILL pass. Either
    way this succeeds (the guard exits by itself once its target is gone: memory-guard-stop.sh)."""
    if not reason_written and guard.poll() is None:
        try:
            guard.send_signal(signal.SIGTERM)
        except OSError:
            pass
    guard.wait()


def run_suite(env: Mapping[str, str], files: Files, machine: Machine, say: Callable[[str], None]) -> int:
    temp, label = env["RUNNER_TEMP"], env["SUITE_LABEL"]
    files.write_text(files.path(temp, "suite-started"), f"{int(machine.clock())}\n")
    # A recording's shape specs wrote their JUnit XML here; the report after this step is this suite's.
    machine.run(["rm", "-rf", "target/test-reports/unit"])
    if machine.run([os.path.join(HERE, "stop-stray-sbt.sh")]) != 0:
        return 1
    stop_sampling = machine.sample_cpu([os.path.join(HERE, "cpu-sampler.sh"), "15"])
    try:
        machine.run([os.path.join(HERE, "mongo-top.sh"), "start"])
        reason = files.path(temp, "suite-memory-guard.txt")
        files.remove(reason)
        sbt = machine.start_suite(suite_command(env), LOG)
        guard = machine.start_guard([os.path.join(HERE, "memory-guard.sh"), str(sbt.pid), reason, LOG], f"{label} memory guard")
        suite = sbt.wait()
        guarded = files.exists(reason) and files.size(reason) > 0
        stop_guard(guard, guarded)
        if guarded:
            say(f"::error::the {label} suite was ended before the runner ran out of memory: "
                f"{files.read_text(reason).rstrip(chr(10))}")
            suite = suite or 1
        machine.run([os.path.join(HERE, "mongo-exec.sh"), "du", "-sh", "/data/db"])
        machine.run([os.path.join(HERE, "mongo-top.sh"), "report"])
        if suite != 0 and env.get("RECORDING") == "true":
            files.append_text(env["GITHUB_OUTPUT"], "failed=true\n")
            say(f"::warning::the recording's suite failed (exit {suite}) -- no verdict over live fallbacks; "
                "Verify scrape recording judges the code on this recording")
            return 0
        return suite
    finally:
        stop_sampling()


class TeedSuite:
    """sbt with both streams teed to the log and to this step's own output; `wait` is sbt's status, after the tee has drained."""

    def __init__(self, argv: Sequence[str], log: str) -> None:
        sys.stdout.flush()
        self.sbt = subprocess.Popen(list(argv), stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.tee = subprocess.Popen(["tee", log], stdin=self.sbt.stdout)
        self.pid = self.sbt.pid

    def wait(self) -> int:
        status = self.sbt.wait()
        self.tee.wait()
        return status if status >= 0 else 128 - status  # a signal's number, as a shell reports it

    def poll(self) -> Optional[int]:
        return self.sbt.poll()

    def send_signal(self, sig: int) -> None:
        self.sbt.send_signal(sig)


class RunnerMachine:
    """The real processes."""

    def run(self, argv: Sequence[str]) -> int:
        return ci_machine.run(argv).returncode

    def sample_cpu(self, argv: Sequence[str]) -> Callable[[], None]:
        return ci_machine.background(argv)

    def start_suite(self, argv: Sequence[str], log: str) -> Handle:
        return TeedSuite(argv, log)

    def start_guard(self, argv: Sequence[str], label: str) -> Handle:
        return subprocess.Popen(list(argv), env={**os.environ, "MEMORY_GUARD_LABEL": label})

    def clock(self) -> float:
        return ci_machine.wall()


def main() -> int:
    """The composition root: the environment, the disk and the processes."""
    return run_suite(ci_machine.environment(), Files.here(), RunnerMachine(), print)


if __name__ == "__main__":
    sys.exit(main())
