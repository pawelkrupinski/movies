"""scripts/lib/governor/jvm_gate.py, jvm_memory.py and cpu_meter.py: a lock holder in this process and one in another
exclude each other on the same files, a slot is held on descriptor 7 and handed off, the governor's admit is asked as
the gate asks it, the memory gate waits while memory is short, and the CPU meter sums a tree's samples.
Run: python3 scripts/lib/governor/jvm_gate_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import threading
import unittest
from typing import Dict, List, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from harness import cli_harness  # noqa: E402
from governor.cpu_meter import CpuMeter, own_tree_meter, sample  # noqa: E402
from governor.jvm_gate import (SLOT_FD, FileLock, Governor, Host, JvmGate, admit_argv, gov_job, governed_width,  # noqa: E402
                               granted_cores, lock_busy, open_descriptors, slot_directory, stdio_for, whole)
from governor.jvm_memory import (Clock, MachineReads, MemoryGate, SlotWait, free_gb_of, holder_label,  # noqa: E402
                                 number_printed, paged_gb_of)
from seams.tool_files import Files, LocalDisk  # noqa: E402
from seams.tool_locks import GateFiles  # noqa: E402

LIB = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
HOLD = ("import os, sys; sys.path.insert(0, sys.argv[1]); from governor.jvm_gate import FileLock; "
        "print('took' if FileLock(sys.argv[2]).take(os.getpid()) else 'busy', flush=True); sys.stdin.read()")


class FakeCommands:
    def __init__(self, admit: int = 0, probe: str = "agentctl governor: admit cores route width\n") -> None:
        self.calls: List[List[str]] = []
        self.admit, self.probe = admit, probe

    def status(self, argv: Sequence[str], pass_fds: Sequence[int] = (), quiet: bool = False,
               out_to_err: bool = False, timeout: Optional[float] = None) -> int:
        self.calls.append(list(argv))
        return self.answer(argv, timeout)

    def answer(self, argv: Sequence[str], timeout: Optional[float]) -> int:
        """What `status` exits with, its call already kept; subclasses decide it."""
        return self.admit if "admit" in argv else 0

    def output(self, argv: Sequence[str]) -> Optional[str]:
        self.calls.append(list(argv))
        return self.probe


class GrantingCommands(FakeCommands):
    """A governor that grants (`gov probe`: grant) `cores`, writing them in each ticket's record as agentctl does."""

    def __init__(self, cores: int) -> None:
        super().__init__(probe="agentctl governor: admit cores route width grant\n")
        self.cores = cores

    def answer(self, argv: Sequence[str], timeout: Optional[float]) -> int:
        if "admit" in argv:
            ticket = argv[list(argv).index("--ticket") + 1]
            with open(ticket[: -len(".lock")] + ".json", "w") as f:
                f.write('{"cores": %d}' % self.cores)
        return super().answer(argv, timeout)


class SweptDisk(LocalDisk):
    """The real disk, where another admitter's sweep removes each file just before this process does."""

    def __init__(self) -> None:
        self.removed: List[str] = []

    def remove(self, path: str) -> None:
        os.remove(path)  # the sweep's
        self.removed.append(path)
        super().remove(path)


class Case(unittest.TestCase):
    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory(prefix="jvm-gate-")
        self.work = os.path.realpath(self.dir.name)
        self.addCleanup(self.dir.cleanup)
        self.said: List[str] = []
        self.env: Dict[str, str] = {"KINOWO_GOVERNOR": "0", "KINOWO_JVM_SLOTS": "2", "KINOWO_MEMORY_GATE": "0"}
        self.addCleanup(self.close_slot)

    @staticmethod
    def close_slot() -> None:
        try:
            os.close(SLOT_FD)
        except OSError:
            pass

    def governed(self) -> str:
        """The case governed: an agentctl the gate can run (its commands answered by a FakeCommands), tickets in the
        work directory; the agentctl's path."""
        agentctl = os.path.join(self.work, "agentctl")
        with open(agentctl, "w") as f:
            f.write("#!/bin/sh\n")
        os.chmod(agentctl, 0o755)
        self.env.update({"KINOWO_GOVERNOR": "1", "KINOWO_GOVERNOR_BIN": agentctl, "AGENTCTL_GOV_DIR": self.work})
        return agentctl

    def gate(self, commands: Optional[FakeCommands] = None, system: str = "Darwin",
             files: Optional[Files] = None) -> JvmGate:
        host = Host(self.env, os.getpid(), system, self.work, lambda: self.work, self.said.append)
        governor = Governor(host, commands or FakeCommands())
        memory = MemoryGate(self.env, Clock(lambda _s: None), self.said.append, lambda: False, system, MachineReads())
        slots = os.path.join(self.work, "slots")
        disk = files or Files(LocalDisk(), self.work)
        return JvmGate(host, governor, memory, SlotWait(memory, slots, disk), slots, GateFiles(),
                       lambda: own_tree_meter(0.1), disk)

    def holder(self, path: str) -> "subprocess.Popen[str]":
        """Another process that takes the lock file and holds it until killed; its first line says whether it took it."""
        os.makedirs(os.path.dirname(path), exist_ok=True)
        proc = subprocess.Popen([sys.executable, "-I", "-B", "-c", HOLD, LIB, path],
                                env=cli_harness.isolated_env(os.environ), stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
        self.addCleanup(lambda: (proc.kill(), proc.wait()))
        return proc


class LocksTest(Case):
    def test_a_holder_here_and_one_in_another_process_exclude_each_other(self) -> None:
        path = os.path.join(self.work, "x.flock")
        mine = FileLock(path)
        self.assertTrue(mine.take(os.getpid()))
        self.assertEqual(f"{os.getpid()}", open(path).read().strip())
        other = self.holder(path)
        self.assertEqual("busy", other.stdout.readline().strip() if other.stdout else "")
        other.kill()
        other.wait()
        mine.give()
        self.assertEqual("", open(path).read())
        holder = self.holder(path)
        self.assertEqual("took", holder.stdout.readline().strip() if holder.stdout else "")
        self.assertTrue(lock_busy(path))
        self.assertFalse(FileLock(path).take(os.getpid()))
        holder.kill()
        holder.wait()
        # macOS lets go of a killed holder's flock a few ms after wait() returns (1 kill in ~120, loaded)
        self.assertTrue(cli_harness.wait_until(lambda: not lock_busy(path)), "the killed holder's lock is released")
        self.assertTrue(FileLock(path).take(os.getpid()))


class SlotsTest(Case):
    def test_slots_are_taken_on_descriptor_7_handed_off_and_freed(self) -> None:
        gate = self.gate()
        self.assertTrue(gate.slot_try())
        self.assertEqual(os.path.join(self.work, "slots/1.flock"), gate.slot)
        self.assertTrue(gate.riding())
        self.assertEqual(gate.slot, self.env["KINOWO_JVM_SLOT_HELD"])
        riding = subprocess.run([sys.executable, "-I", "-B", "-c", f"import os; os.fstat({SLOT_FD}); print(os.environ['KINOWO_JVM_SLOT_HELD'])"],
                                pass_fds=(SLOT_FD,), env={**cli_harness.isolated_env(os.environ), **self.env},
                                capture_output=True, text=True)
        self.assertEqual(gate.slot, riding.stdout.strip(), "a child rides the holder's slot: its descriptor and its name")
        other = self.gate()
        gate.hand_off(4242)
        self.assertEqual("4242", open(os.path.join(self.work, "slots/1.flock")).read().strip())
        self.assertNotIn("KINOWO_JVM_SLOT_HELD", self.env)
        self.assertFalse(lock_busy(os.path.join(self.work, "slots/1.flock")), "handed off to no live holder: freed")
        self.assertTrue(other.slot_try())
        other.release()
        self.assertFalse(lock_busy(other.slot or os.path.join(self.work, "slots/1.flock")))

    def test_a_slot_wait_goes_ahead_past_its_deadline_while_memory_is_not_short(self) -> None:
        self.env.update({"KINOWO_JVM_SLOTS": "1", "KINOWO_JVM_SLOT_MAX_WAIT": "0"})
        holder = self.holder(os.path.join(self.work, "jvm-slots", "1.flock"))
        self.assertEqual("took", holder.stdout.readline().strip() if holder.stdout else "")
        gate = self.gate()
        gate.slot_dir = gate.slot_wait.slot_dir = os.path.join(self.work, "jvm-slots")
        gate.slot_take("tool")
        self.assertEqual("", gate.slot)
        self.assertEqual(["[tool] every JVM slot still busy after 0s: starting anyway"], self.said)


class GovernorTest(Case):
    def test_a_ticket_is_admitted_as_the_shell_gate_asks_for_it(self) -> None:
        agentctl = self.governed()
        self.env.update({"KINOWO_GOV_CLASS": "check", "PWD": "/here"})
        commands = FakeCommands()
        gate = self.gate(commands)
        self.env["KINOWO_GOV_JOB"] = "keeper"
        gate.slot_take("sbt-warm")
        probe, admit = commands.calls
        self.assertEqual([agentctl, "gov", "probe"], probe)
        self.assertEqual(["gov", "admit", "--fd", "7", "--ticket", gate.slot, "--class", "check", "--mem", "5", "--label",
                          "sbt-warm", "--pid", str(os.getpid()), "--cwd", "/here", "--job", "keeper"], admit[1:])
        self.assertEqual(f"{agentctl}|admit cores route width", self.env["KINOWO_GOVERNOR_FEATURES"])
        self.assertTrue(gate.riding())
        gate.cpu_take("sbt-warm testOnly", "testOnly")
        self.assertEqual(2, len(commands.calls), "a process holding a ticket takes no second one")
        gate.release()
        self.env["AGENTCTL_GOV_DIR"] = os.path.join(self.work, "refused")
        refused = self.gate(FakeCommands(admit=1))
        refused.slot_take("tool")
        self.assertEqual(f"[tool] the governor ({agentctl} gov admit) failed: starting without a ticket", self.said[-1])
        self.assertEqual([], os.listdir(self.env["AGENTCTL_GOV_DIR"]), "a refused ticket's file removed")

    def test_a_core_given_back_after_a_sweep_removed_its_ticket_is_no_error(self) -> None:
        self.governed()
        disk = SweptDisk()
        gate = self.gate(FakeCommands(), files=Files(disk, self.work))
        held = gate.core_try("pool", "tests")
        assert held is not None
        gate.core_give(held)  # the sweep removed the file first: FileNotFoundError before the fix
        self.assertEqual([held[1]], disk.removed)
        self.assertFalse(os.path.exists(held[1]))
        with self.assertRaises(OSError):
            os.fstat(held[0])  # the descriptor closed all the same

    def test_jobs_cores_and_cpu_options(self) -> None:
        self.assertEqual(["keeper", "keeper", "what-if", "slice", "measure", "compile", "job"],
                         [gov_job({}, label) for label in ("sbt-warm", "keeper", "identity-what-if x", "identity-slice",
                                                           "identity-measure-local", "identity-tools", "other")])
        self.assertEqual("x", gov_job({"KINOWO_GOV_JOB": "x"}, "sbt-warm"))
        self.assertEqual([1, 1, 4], [whole("0.5"), whole("1.5"), whole("4")])
        self.assertEqual("-XX:ActiveProcessorCount=4", self.gate().cpu_options())
        self.assertEqual("", self.gate(system="Linux").cpu_options())
        self.env["KINOWO_JVM_CPUS"] = "0"
        self.assertEqual("", self.gate().cpu_options())

    def test_a_process_riding_its_parents_ticket_still_rides_it_after_a_hand_off_or_a_release(self) -> None:
        """sbt-warm under a parent's ticket hands its (absent) slot to its keeper, then takes its command's cores: the
        shell gate's hand-off and release did nothing without a slot of this process's own, so it still rode the
        parent's ticket and took none -- never a second one, its descriptor 7 dup2'd over the parent's."""
        agentctl = self.governed()
        parents = os.path.join(self.work, "parents-ticket.lock")
        self.env["KINOWO_JVM_SLOT_HELD"] = parents
        inherited = os.open(parents, os.O_WRONLY | os.O_CREAT, 0o644)
        os.dup2(inherited, SLOT_FD)
        os.close(inherited)
        commands = FakeCommands()
        gate = self.gate(commands)
        self.assertTrue(gate.riding())
        gate.hand_off(4242)
        gate.cpu_take("sbt-warm testOnly", "testOnly")
        gate.release()
        self.assertTrue(gate.riding(), "still riding the parent's ticket")
        self.assertEqual(parents, self.env.get("KINOWO_JVM_SLOT_HELD"))
        self.assertEqual([], [c for c in commands.calls if "admit" in c], "no second ticket under the parent's")
        self.assertEqual(os.stat(parents).st_ino, os.fstat(SLOT_FD).st_ino, "descriptor 7 is still the parent's ticket")


class BlockingCommands(FakeCommands):
    """A governor whose admit waits until `queue` is set or `hold` seconds pass (its queue), or until the caller's
    bound ends it (124). Unset by default: the wait is the governor's queue, bounded."""

    def __init__(self, hold: float, queue: Optional[threading.Event] = None) -> None:
        super().__init__()
        self.hold = hold
        self.queue = queue or threading.Event()

    def answer(self, argv: Sequence[str], timeout: Optional[float]) -> int:
        if "admit" not in argv:
            return super().answer(argv, timeout)
        if timeout is not None and timeout < self.hold:
            self.queue.wait(timeout)
            return 124
        self.queue.wait(self.hold)
        return 0


class Notices(List[str]):
    """The lines said; `enough` is set once `want` of them contain `about`. A queue that ends on it ends on what was
    said, not on a race between the notice thread and the clock (a starved runner gave it 2 turns in 0.4 s: #876)."""

    def __init__(self, about: str, want: int) -> None:
        super().__init__()
        self.about, self.want = about, want
        self.enough = threading.Event()

    def append(self, line: str) -> None:
        super().append(line)
        if sum(self.about in said for said in self) >= self.want:
            self.enough.set()


class WaitTest(Case):
    def test_a_ticket_wait_says_what_it_waits_for_every_interval_and_that_it_is_by_design(self) -> None:
        self.governed()
        self.env["KINOWO_GOV_WAIT_SAY_SECONDS"] = "0.05"
        about = "still waiting for the governor's ticket for sbt-warm"
        self.said = Notices(about, 3)
        self.assertTrue(self.gate(BlockingCommands(30, queue=self.said.enough)).hold("sbt-warm", "compile"))
        waits = [line for line in self.said if about in line]
        self.assertGreaterEqual(len(waits), 3, self.said)
        self.assertIn("the governor admits by cores and memory, so this is its queue, not a hang", waits[0])

    def test_a_wait_past_its_bound_fails_with_how_long_and_for_what_not_silence(self) -> None:
        self.governed()
        stall = os.path.join(self.work, "stalled")
        self.env.update({"KINOWO_GOV_WAIT_SAY_SECONDS": "0.05", "KINOWO_GOV_ADMIT_SECONDS": "0.3", "KINOWO_STALL_FILE": stall})
        with self.assertRaises(SystemExit) as ended:
            self.gate(BlockingCommands(30)).hold("sbt-warm", "compile")
        self.assertEqual(75, ended.exception.code)
        self.assertRegex(self.said[-1], r"^governor busy: waited \d+s for a ticket for sbt-warm")
        with open(stall) as f:
            self.assertEqual(self.said[-1] + "\n", f.read())

    def test_a_quick_admit_says_nothing(self) -> None:
        self.governed()
        self.assertTrue(self.gate(FakeCommands()).hold("sbt-warm", "compile"))
        self.assertEqual([], [line for line in self.said if "waiting" in line])


class GrantTest(Case):
    def granting(self, cores: int) -> FakeCommands:
        """The case governed by a GrantingCommands."""
        self.governed()
        return GrantingCommands(cores)

    def test_a_grant_narrower_than_the_ask_sizes_the_pool_down(self) -> None:
        commands = self.granting(2)
        gate = self.gate(commands)
        self.assertEqual(2, gate.width("run-script-tests", "script-tests", 8))
        self.assertEqual("2", self.env["AGENTCTL_GOV_WIDTH"])
        admit = commands.calls[-1]
        self.assertEqual(["--job", "script-tests", "--cores", "8", "--min-cores", "1"], admit[admit.index("--job"):])
        gate.release()

    def test_a_fixed_pool_asks_its_width_and_a_ticket_already_held_takes_none(self) -> None:
        commands = self.granting(2)
        gate = self.gate(commands)
        self.assertEqual(8, gate.width("suite", "suite", 8, fixed=True))
        self.assertNotIn("--min-cores", commands.calls[-1])
        gate.release()
        self.env["AGENTCTL_GOV_WIDTH"] = "3"
        calls = len(commands.calls)
        self.assertEqual(3, self.gate(commands).width("x", "x", 8))
        self.assertEqual(calls, len(commands.calls))

    def test_a_held_job_asks_its_class_job_cores_and_memory_and_is_given_back_with_its_usage(self) -> None:
        commands = self.granting(4)
        gate = self.gate(commands)
        self.assertTrue(gate.hold("script-tests", "script-tests", "6", "2", as_class="measure"))
        admit = commands.calls[-1]
        self.assertEqual(["--class", "measure", "--mem", "2", "--label", "script-tests"], admit[admit.index("--class"):][:6])
        self.assertEqual(["--job", "script-tests", "--cores", "6"], admit[admit.index("--job"):])
        self.assertNotIn("KINOWO_GOV_CLASS", self.env)
        self.assertFalse(gate.hold("again", "j"), "a process holding a ticket of its own takes no second")
        gate.release()
        self.assertIn("usage", [c[2] for c in commands.calls if c[1:2] == ["gov"]])

    def test_a_held_job_takes_nothing_without_a_governor_riding_or_under_a_checks_hook_and_warns_when_refused(self) -> None:
        self.granting(4)
        self.env["KINOWO_GOVERNOR"] = "0"
        self.assertFalse(self.gate().hold("t", "j"))
        self.env.update({"KINOWO_GOVERNOR": "1", "KINOWO_GOV_CPU_HELD": "1"})
        self.assertFalse(self.gate().hold("t", "j"))
        del self.env["KINOWO_GOV_CPU_HELD"]
        self.assertFalse(self.gate(FakeCommands(admit=1)).hold("t", "j"))
        self.assertEqual([f"[t] the governor ({self.env['KINOWO_GOVERNOR_BIN']} gov admit) failed: running without a ticket"],
                         [line for line in self.said if "failed" in line])

    def test_a_ticket_records_the_cpu_of_its_whole_tree_not_its_width(self) -> None:
        commands = self.granting(4)
        gate = self.gate(commands)
        self.assertEqual(1, gate.width("run-script-tests", "script-tests", 1))
        cli_harness.burn_then_idle()
        gate.release()
        [usage] = [c for c in commands.calls if c[1:3] == ["gov", "usage"]]
        self.assertEqual("tree", usage[usage.index("--meter") + 1])
        cpu, wall = cli_harness.usage_seconds(usage)
        self.assertGreaterEqual(cpu, cli_harness.BUSY_CPU_SECONDS, "the CPU its three busy children burned")
        self.assertLess(cpu, wall, "not its width of 1 over the wall")


class MemoryTest(Case):
    def test_the_gate_waits_while_memory_is_short_and_says_so(self) -> None:
        marks = os.path.join(self.work, "polls")
        self.env.update({"KINOWO_MEMORY_GATE": "1", "KINOWO_MEMORY_GATE_FREE_PROBE": "echo 0", "KINOWO_MEMORY_GATE_POLL": "1",
                         "KINOWO_MEMORY_GATE_PROBE": f"echo x >> {marks}; [ $(wc -l < {marks}) -ge 3 ] && echo 1 || echo 30"})
        gate = self.gate()
        gate.memory.wait("t")
        self.assertTrue(self.said[0].startswith("[t] memory gate: 30 GB paged out, 0 GB free (over KINOWO_MEMORY_GATE_GB=20"))
        self.assertEqual("[t] memory gate: open after 2s", self.said[-1])


class SlotDirectoryTest(unittest.TestCase):
    def test_the_slots_live_in_the_given_cache_else_the_environments_else_home(self) -> None:
        env = {"KINOWO_IDENTITY_CACHE": "/env-cache"}
        self.assertEqual("/given/jvm-slots", slot_directory(env, "/home", "/given"))
        self.assertEqual("/env-cache/jvm-slots", slot_directory(env, "/home"))
        self.assertEqual("/home/.cache/kinowo-identity/jvm-slots", slot_directory({}, "/home"))


class GateValuesTest(unittest.TestCase):
    def test_the_admit_command_carries_the_ticket_the_charge_and_try_only_when_asked(self) -> None:
        argv = admit_argv("/bin/agentctl", "/t/1.lock", "agent", "5", "lbl", 42, "/cwd", ["--job", "j"], False)
        self.assertEqual(["/bin/agentctl", "gov", "admit", "--fd", "7", "--ticket", "/t/1.lock", "--class", "agent", "--mem",
                          "5", "--label", "lbl", "--pid", "42", "--cwd", "/cwd", "--job", "j"], argv)
        self.assertEqual(["--try"], admit_argv("g", "t", "c", "1", "l", 1, "/", [], True)[-1:])

    def test_the_width_is_the_granted_whole_cores_else_the_charged_ones_and_none_without_a_charge(self) -> None:
        self.assertIsNone(governed_width("2.5", None))
        self.assertIsNone(governed_width("2.5", ""))
        self.assertEqual("2", governed_width("2.5", "6"))
        self.assertEqual("6", governed_width(None, "6"))
        self.assertEqual("1", governed_width(None, "0.5"))

    def test_a_ticket_record_grants_the_cores_it_names_when_numeric(self) -> None:
        self.assertEqual("3", granted_cores({"cores": 3}))
        self.assertEqual("1.5", granted_cores({"cores": 1.5}))
        self.assertIsNone(granted_cores({"cores": "3"}))
        self.assertIsNone(granted_cores({}))
        self.assertIsNone(granted_cores([3]))

    def test_a_quiet_command_has_no_output_and_otherwise_stdout_may_go_to_stderr(self) -> None:
        self.assertEqual((subprocess.DEVNULL, subprocess.DEVNULL), stdio_for(True, True))
        self.assertEqual((2, None), stdio_for(False, True))
        self.assertEqual((None, None), stdio_for(False, False))

    def test_only_descriptors_that_are_open_are_kept(self) -> None:
        read, write = os.pipe()
        try:
            self.assertEqual((read, write), open_descriptors((read, 9999, write)))
        finally:
            os.close(read)
            os.close(write)
        self.assertEqual((), open_descriptors((read,)))


class HolderLabelTest(unittest.TestCase):
    def test_a_holder_is_named_by_its_scripts_tool_first_argument_and_checkout(self) -> None:
        self.assertEqual("sbt-warm --keep, movies-wt/x", holder_label("/bin/bash /Users/p/projects/movies-wt/x/scripts/sbt-warm --keep a b"))

    def test_no_args_is_gone_and_a_foreign_process_is_cut_to_sixty_characters(self) -> None:
        self.assertEqual("gone", holder_label(""))
        self.assertEqual("x" * 60, holder_label("x" * 90))


class MeterTest(unittest.TestCase):
    def test_a_trees_cpu_is_its_samples_growth(self) -> None:
        self.assertEqual({1: 6012, 2: 366012, 3: 9006012}, sample([1, 2, 3], lambda: " 1 0 01:00.12\n 2 0 01:01:00.12\n 3 0 1-01:01:00.12\n"))
        self.assertEqual({4: 29, 5: 57}, sample([4, 5], lambda: " 4 0 0:00.29\n 5 0 0:00.57\n"))   # rounded: a float's 28.999... is 29
        self.assertEqual({6: 0}, sample([6], lambda: " 6 0 1:x\n"))   # a torn ps row reads 0, it does not stop the sampler
        listing = " 10  1 0:01.00\n 11 10 0:02.00\n 12 11 1:00.00\n 99  1 9:00.00\n"
        self.assertEqual({10: 100, 11: 200, 12: 6000}, sample([10], lambda: listing))
        samples = iter([{10: 100, 11: 200}, {10: 300, 11: 250, 12: 500}])
        meter = CpuMeter(lambda: [10], 60, lambda _p: True, lambda _roots: next(samples))
        meter.start()
        self.assertEqual(7, meter.stop())
        self.assertEqual(0, CpuMeter(lambda: [], 1, lambda _p: True).stop())


class FakeReads:
    """The machine's figures as a test sets them: no sysctl, no vm_stat, no ps."""

    def __init__(self, paged: "list[Optional[int]]", free: "list[Optional[int]]") -> None:
        self.paged_gb_answers, self.free_gb_answers = list(paged), list(free)

    def shell_number(self, command: str) -> Optional[int]:
        return None

    def paged_gb(self) -> Optional[int]:
        return self.paged_gb_answers.pop(0)

    def free_gb(self) -> Optional[int]:
        return self.free_gb_answers.pop(0)

    def top_holders(self) -> str:
        return "java 9.0 GB (pid 1)"

    def holder_what(self, pid: str) -> str:
        return f"holder {pid}"


class MemoryFiguresTest(unittest.TestCase):
    """What the memory gate decides from figures it is handed: parsed from text, then waited on, with no machine."""

    def test_a_probe_prints_a_whole_number_or_none(self) -> None:
        self.assertEqual((21, -3, None, None), (number_printed("21\n"), number_printed(" -3 "), number_printed(""),
                                               number_printed("1.5")))

    def test_swap_used_and_the_compressors_pages_are_paged_gb_and_anything_unreadable_is_none(self) -> None:
        swap = "total = 8192.00M  used = 2048.00M  free = 6144.00M"
        vm = "Pages occupied by compressor:    1.048.576."
        self.assertEqual(6, paged_gb_of(swap, "4096\n", vm))  # 2 GB swap + 1048576 * 4096 B = 4 GB
        self.assertIsNone(paged_gb_of("no swap", "4096", vm))
        self.assertIsNone(paged_gb_of(swap, "x", vm))
        self.assertIsNone(paged_gb_of(swap, "4096", "nothing"))

    def test_free_inactive_and_speculative_pages_are_free_gb(self) -> None:
        vm = "Pages free:   262144.\nPages inactive:   262144.\nPages speculative:   0.\nPages wired down:   999."
        self.assertEqual(2, free_gb_of("4096", vm))
        self.assertIsNone(free_gb_of("", vm))

    def test_the_gate_waits_while_paged_past_the_budget_and_short_of_free_ram_then_says_it_opened(self) -> None:
        said: "list[str]" = []
        slept: "list[float]" = []
        env = {"KINOWO_MEMORY_GATE_POLL": "15"}
        gate = MemoryGate(env, Clock(slept.append), said.append, lambda: False, "Darwin",
                          FakeReads(paged=[30, 30, 5], free=[1, 1]))
        gate.wait("tool")
        self.assertEqual([15, 15], slept)
        self.assertIn("[tool] memory gate: 30 GB paged out, 1 GB free", said[0])
        self.assertEqual("[tool] memory gate: open after 30s", said[-1])

    def test_a_gate_the_governor_covers_never_waits(self) -> None:
        gate = MemoryGate({}, Clock(lambda _s: None), lambda _l: None, lambda: True, "Darwin", FakeReads([99], [0]))
        gate.wait("tool")
        self.assertEqual([99], gate.reads.paged_gb_answers)  # type: ignore[attr-defined]


if __name__ == "__main__":
    unittest.main()
