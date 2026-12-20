#!/usr/bin/env python3
"""scripts/jvm-gate, black-box (cli_harness): THE LOCK'S LIFETIME. A slot (or a lock) the gate holds for a command is a
kernel lock on a descriptor the command inherits: held while the command runs, free the moment it and everything it
started have ended -- by exiting, by SIGKILL (no trap, no clean-up), by the gate's own SIGTERM passed on -- and a waiter
is admitted at once after. Also: a child of a holder rides it (no second slot, no wait on its own parent), the exit
status is the command's, the slots are the machine's (KINOWO_JVM_SLOTS) and `busy` says who holds what.
Run: python3 scripts/jvm_gate_cli_test.py"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import unittest
from typing import Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import jvm_gate_cli  # noqa: E402

SLEEPS = "import os, signal, sys; open(sys.argv[1], 'w').write(str(os.getpid())); signal.pause()"
RODE = """
import os, sys
held = os.environ.get("KINOWO_JVM_SLOT_HELD", "")
try:
    os.fstat(7)
    print("rode " + os.path.basename(held))
except OSError:
    print("none")
"""


def holder_of(path: str) -> str:
    with open(path) as f:
        return f.read().strip()


class JvmGateCliTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts", "jvm-gate")

    def setUp(self) -> None:
        super().setUp()
        self.slots = self.path("cache", "jvm-slots")
        self.sleeper = self.write("sleeper.py", SLEEPS)
        self.rode = self.write("rode.py", RODE)
        self.started: List["subprocess.Popen[str]"] = []
        self.addCleanup(self.end_all)

    def end_all(self) -> None:
        for proc in self.started:
            cli_harness.kill_group(proc)
            proc.wait()
            for stream in (proc.stdout, proc.stderr):
                if stream:
                    stream.close()

    def environment(self, **extra: Optional[str]) -> Dict[str, str]:
        base = {"KINOWO_JVM_SLOTS": "1", "KINOWO_IDENTITY_CACHE": self.path("cache"), "KINOWO_JVM_SLOT_POLL": "0.05",
                "KINOWO_JVM_SLOT_HELD": None, "KINOWO_GATE_LOCK_POLL": "0.05"}
        return self.env({**base, **extra})

    def start(self, *args: str, **extra: Optional[str]) -> "subprocess.Popen[str]":
        proc = subprocess.Popen([self.TOOL, *args], env=self.environment(**extra), stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, text=True, start_new_session=True)
        self.started.append(proc)
        return proc

    def pid_of(self, name: str) -> int:
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path(name)) and bool(self.read(name))), name)
        return int(self.read(name))

    def state(self, lock: str) -> str:
        return self.run_tool("busy", lock, env=self.environment()).stdout.strip()

    def free(self, lock: str) -> bool:
        # macOS lets go of a killed holder's flock a few ms after wait() returns
        return cli_harness.wait_until(lambda: self.state(lock) == "free")

    def test_a_slot_is_held_while_the_command_runs_and_free_when_it_exits(self) -> None:
        slot = os.path.join(self.slots, "1.flock")
        gate = self.start("slot", "t", "--", sys.executable, self.sleeper, self.path("pid"))
        child = self.pid_of("pid")
        self.assertEqual(("held", str(gate.pid)), (self.state(slot), holder_of(slot)))
        os.kill(child, signal.SIGTERM)
        self.assertEqual(128 + signal.SIGTERM, gate.wait(timeout=60))
        self.assertTrue(self.free(slot))

    def test_a_command_killed_hard_frees_the_slot_and_a_waiter_is_admitted(self) -> None:
        slot = os.path.join(self.slots, "1.flock")
        first = self.start("slot", "first", "--", sys.executable, self.sleeper, self.path("pid"))
        child = self.pid_of("pid")
        waiter = self.start("slot", "second", "--", sys.executable, "-c", f"open({self.path('admitted')!r}, 'w').close()")
        self.assertFalse(cli_harness.wait_until(lambda: os.path.exists(self.path("admitted")), bound=1.5),
                         "every slot is busy: the waiter waits, never starting on time alone")
        os.kill(child, signal.SIGKILL)
        self.assertEqual(128 + signal.SIGKILL, first.wait(timeout=60))
        self.assertEqual(0, waiter.wait(timeout=60), waiter.stderr.read() if waiter.stderr else "")
        self.assertTrue(os.path.exists(self.path("admitted")))
        self.assertTrue(self.free(slot))

    def test_the_gate_ended_with_sigterm_passes_it_on_and_gives_the_slot_back(self) -> None:
        slot = os.path.join(self.slots, "1.flock")
        gate = self.start("slot", "t", "--", sys.executable, self.sleeper, self.path("pid"))
        child = self.pid_of("pid")
        gate.send_signal(signal.SIGTERM)
        self.assertEqual(128 + signal.SIGTERM, gate.wait(timeout=60))
        self.assertTrue(cli_harness.wait_until(lambda: not cli_harness.alive(child)), "the command was ended too")
        self.assertTrue(self.free(slot))

    def test_a_gate_killed_hard_leaves_the_slot_held_by_the_command_until_it_ends(self) -> None:
        slot = os.path.join(self.slots, "1.flock")
        gate = self.start("slot", "t", "--", sys.executable, self.sleeper, self.path("pid"))
        child = self.pid_of("pid")
        os.kill(gate.pid, signal.SIGKILL)
        gate.wait(timeout=60)
        self.assertEqual("held", self.state(slot), "the command inherited the descriptor: still counted")
        os.kill(child, signal.SIGKILL)
        self.assertTrue(self.free(slot))

    def test_a_child_of_a_holder_rides_its_slot_and_waits_for_nothing(self) -> None:
        inner = f"{self.TOOL} slot inner -- {sys.executable} {self.rode}"
        done = self.run_tool("slot", "outer", "--", "sh", "-c", inner, env=self.environment(KINOWO_JVM_SLOT_MAX_WAIT="0"))
        self.assertEqual(("rode 1.flock\n", 0), (done.stdout, done.code), done.output)

    def test_the_slots_are_the_machines_and_a_free_one_is_the_next(self) -> None:
        gates = []
        for n in (1, 2):
            gates.append(self.start("slot", f"t{n}", "--", sys.executable, self.sleeper, self.path(f"pid{n}"),
                                    KINOWO_JVM_SLOTS="2"))
            self.pid_of(f"pid{n}")
        self.assertEqual(["held", "held"], [self.state(os.path.join(self.slots, f"{n}.flock")) for n in (1, 2)])

    def test_no_slots_runs_the_command_at_once_and_its_status_is_the_commands(self) -> None:
        done = self.run_tool("slot", "t", "--", sys.executable, "-c", "import sys; sys.exit(7)",
                             env=self.environment(KINOWO_JVM_SLOTS="0"))
        self.assertEqual((7, False), (done.code, os.path.exists(self.slots)), done.output)

    def test_cpu_options_prints_nothing_when_the_jvm_takes_no_option(self) -> None:
        # a caller prefixes each line with sbt's -J: an empty line was an empty java argument, read as the main class
        # (the stamp carry's build on Linux ci-runner: "Could not find or load main class ")
        done = self.run_tool("cpu-options", env=self.environment(KINOWO_JVM_CPUS="0"))
        self.assertEqual((0, ""), (done.code, done.stdout), done.output)

    def test_a_lock_is_held_for_the_command_free_after_it_and_a_second_waits_its_turn(self) -> None:
        lock = self.path("locks", "tree.flock")
        first = self.start("lock", lock, "--name", "tree", "--", sys.executable, self.sleeper, self.path("pid"))
        child = self.pid_of("pid")
        self.assertEqual(("held", str(first.pid)), (self.state(lock), holder_of(lock)))
        busy = self.run_tool("lock", lock, "--name", "tree", "--wait", "0", "--tool", "spec", "--", "true",
                             env=self.environment())
        self.assertEqual((1, True), (busy.code, f"[spec] gave up after 0s waiting for tree (held by pid {first.pid}; "
                                                f"{lock})" in busy.stderr), busy.output)
        second = self.start("lock", lock, "--", sys.executable, "-c", f"open({self.path('turn')!r}, 'w').close()")
        self.assertFalse(cli_harness.wait_until(lambda: os.path.exists(self.path("turn")), bound=1.0))
        os.kill(child, signal.SIGKILL)
        self.assertEqual(0, second.wait(timeout=60))
        self.assertTrue(os.path.exists(self.path("turn")))
        self.assertTrue(self.free(lock))

    def test_a_lock_held_without_a_command_is_free_the_moment_its_holder_is_killed(self) -> None:
        lock = self.path("locks", "held.flock")
        holder = self.start("lock", lock, "--wait", "0")
        self.assertTrue(cli_harness.wait_until(lambda: self.state(lock) == "held"))
        self.assertEqual(str(holder.pid), holder_of(lock))
        os.kill(holder.pid, signal.SIGKILL)
        holder.wait(timeout=60)
        self.assertTrue(self.free(lock))

    def test_a_command_that_cannot_be_run_says_so_as_a_shell_does(self) -> None:
        done = self.run_tool("slot", "t", "--", self.path("none"), env=self.environment())
        self.assertEqual((127, True), (done.code, "command not found" in done.stderr), done.output)


class DecisionsTest(unittest.TestCase):
    """The pure decisions of the command: how its arguments are read, how long a waiter waits and what it says, what a
    keeper reports."""

    def test_arguments_are_exactly_the_words_options_and_command_asked_for(self) -> None:
        read = jvm_gate_cli.parsed(["label", "--", "echo", "hi"], 1)
        self.assertEqual((["label"], {}, ["echo", "hi"]), read and tuple(read))
        self.assertIsNone(jvm_gate_cli.parsed(["a", "b", "--", "x"], 1))
        self.assertIsNone(jvm_gate_cli.parsed(["a"], 1), "a command is required")
        self.assertIsNotNone(jvm_gate_cli.parsed(["a"], 1, command=False))
        self.assertIsNone(jvm_gate_cli.parsed(["a", "--nope"], 1, command=False), "an unknown option")
        self.assertIsNone(jvm_gate_cli.parsed(["a", "--", "x"], 1, ("--log",), required=("--log",)), "a required option")

    def test_a_lock_request_reads_its_options_over_the_environment(self) -> None:
        env = {"KINOWO_IDENTITY_LOCK_WAIT": "7", "KINOWO_GATE_LOCK_POLL": "0.5"}
        request = jvm_gate_cli.lock_request(["/x/y.lock", "--tool", "t"], env)
        self.assertEqual(("/x/y.lock", "y.lock", "t", 7.0, 0.5, []), request and tuple(request))
        self.assertEqual(3.0, (jvm_gate_cli.lock_request(["/x", "--wait", "3"], env) or request).wait)
        self.assertIsNone(jvm_gate_cli.lock_request([], env))

    def test_a_waiter_tries_at_each_poll_until_the_first_at_or_past_the_deadline(self) -> None:
        request = jvm_gate_cli.LockRequest("/l", "n", "t", 1.0, 0.5, [])
        self.assertEqual([0.0, 0.5, 1.0], jvm_gate_cli.wait_rounds(request))
        self.assertEqual([0.0], jvm_gate_cli.wait_rounds(request._replace(wait=0.0)))

    def test_a_waiter_announces_each_minute_and_gives_up_at_the_deadline(self) -> None:
        request = jvm_gate_cli.LockRequest("/l", "n", "t", 120.0, 2.0, [])
        self.assertEqual(("[t] waiting for another agent's n (pid 42)", 2.0), jvm_gate_cli.wait_step(request, 60.0, "42\n"))
        self.assertEqual((None, 2.0), jvm_gate_cli.wait_step(request, 62.0, "42"))
        self.assertEqual(("[t] gave up after 120s waiting for n (held by pid ?; /l)", 0.0), jvm_gate_cli.wait_step(request, 120.0, ""))

    def test_a_keeper_speaks_only_when_asked_and_says_whether_it_holds_a_slot(self) -> None:
        quiet = jvm_gate_cli.KeeperRequest(5, "p", "tool", False)
        loud = quiet._replace(says=True)
        self.assertIsNone(jvm_gate_cli.keeper_greeting(quiet, 9, "/s/slot-1", True))
        self.assertIsNone(jvm_gate_cli.keeper_farewell(quiet))
        self.assertEqual("[tool] keeper of kept JVM 5: pid 9, holding JVM slot slot-1", jvm_gate_cli.keeper_greeting(loud, 9, "/s/slot-1", True))
        self.assertEqual("[tool] keeper of kept JVM 5: pid 9, no JVM slot yet", jvm_gate_cli.keeper_greeting(loud, 9, "", False))
        self.assertEqual("[tool] kept JVM 5 gone: done", jvm_gate_cli.keeper_farewell(loud))
        self.assertEqual((7, "pat", "identity", True), tuple(jvm_gate_cli.keeper_request(["7", "pat", "--says"]) or ()))
        self.assertIsNone(jvm_gate_cli.keeper_request(["x", "pat"]), "the pid is digits")


if __name__ == "__main__":
    unittest.main()
