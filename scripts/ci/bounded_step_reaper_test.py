#!/usr/bin/env python3
"""scripts/ci/bounded_step.py's decisions and its reap, in memory: the record's reading, the marks in /proc's environments,
the ending of a running step (TERM on a signal, KILL after the grace), and the reaper over a fake process table -- what it
ends first, what it ends again on every pass, when it calls the group gone, and what it says. The process-level cases are
bounded_step_test.py's, through the stub the workflows source.
Run: python3 scripts/ci/bounded_step_reaper_test.py"""
from __future__ import annotations

import os
import signal
import sys
import unittest
from typing import Dict, List, Optional, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import bounded_step as step  # noqa: E402
from seams.tool_files import Files  # noqa: E402

DIRECTORY = "/temp/bounded-steps"


class FakeProcesses:
    """A process table: the targets alive, the pids each id marks, and a handler for what a signal does to a target."""

    def __init__(self) -> None:
        self.alive_targets: Set[step.Target] = set()
        self.marks: Dict[str, List[int]] = {}
        self.sent: List[Tuple[step.Target, int]] = []
        self.sleeps = 0
        self.groups: Dict[int, int] = {}              # pid -> its process group
        self.ignoring: Set[step.Target] = set()      # these ignore TERM
        self.unkillable: Set[step.Target] = set()    # these survive KILL too

    def send(self, target: step.Target, signum: int) -> bool:
        if target not in self.alive_targets:
            return False
        self.sent.append((target, signum))
        if signum == signal.SIGKILL and target not in self.unkillable or signum == signal.SIGTERM and target not in self.ignoring:
            self.alive_targets.discard(target)
        return True

    def alive(self, target: step.Target) -> bool:
        return target in self.alive_targets

    def marked(self, step_id: str) -> List[int]:
        return [pid for pid in self.marks.get(step_id, []) if step.Target(pid, False) in self.alive_targets]

    def group_of(self, pid: int) -> Optional[int]:
        return self.groups.get(pid)

    def sleep(self, seconds: float) -> None:
        self.sleeps += 1


class DecisionsTest(unittest.TestCase):
    def test_a_record_is_its_group_and_the_script_that_ran(self) -> None:
        self.assertEqual(("123", "/runner/_temp/a b.sh"), step.parse_record("123 /runner/_temp/a b.sh\nignored\n"))
        self.assertEqual(("123", ""), step.parse_record("123\n"))
        self.assertEqual(("", ""), step.parse_record(""))

    def test_the_warning_names_the_script_or_says_a_bounded_step(self) -> None:
        self.assertEqual("::warning::ending what a timed-out step left running (x.sh, process group 7)", step.warning("x.sh", "7"))
        self.assertIn("(a bounded step, process group 7)", step.warning("", "7"))

    def test_a_pid_is_marked_by_a_whole_entry_never_by_a_prefix_or_by_the_reapers_own(self) -> None:
        environments = {1: b"A=1\0BOUNDED_STEP=100-1-2\0", 2: b"BOUNDED_STEP=100-1-23\0", 3: b"X=BOUNDED_STEP=100-1-2\0",
                        4: b"BOUNDED_STEP=100-1-2", 5: b"", 6: b"BOUNDED_STEP=100-1-2\0"}
        self.assertEqual([1, 4], step.marked_pids(environments, "100-1-2", own=6))

    def test_the_records_directory_follows_runner_temp_then_tmpdir_then_tmp(self) -> None:
        self.assertEqual("/r/bounded-steps", step.steps_directory({"RUNNER_TEMP": "/r", "TMPDIR": "/t"}))
        self.assertEqual("/t/bounded-steps", step.steps_directory({"RUNNER_TEMP": "", "TMPDIR": "/t"}))
        self.assertEqual("/tmp/bounded-steps", step.steps_directory({}))

    def test_the_bounded_run_keeps_the_options_the_step_had(self) -> None:
        self.assertEqual(["bash", "--noprofile", "--norc", "-e", "-o", "pipefail", "s.sh", "a", "b c"], step.bash_command(True, True, "s.sh", ["a", "b c"]))
        self.assertEqual(["bash", "--noprofile", "--norc", "s.sh"], step.bash_command(False, False, "s.sh", []))

    def test_run_arguments_are_flags_then_the_script_and_its_arguments(self) -> None:
        self.assertEqual((True, False, "s.sh", ["x", "--pipefail"]), step.parse_run(["--errexit", "--", "s.sh", "x", "--pipefail"]))

    def test_the_ending_terms_on_a_signal_and_kills_once_when_the_grace_has_run_out(self) -> None:
        term, kill = signal.SIGTERM, signal.SIGKILL
        quiet, sends = step.next_ending(step.Ending(), False, 10.0, 30.0)
        self.assertEqual((step.Ending(), []), (quiet, sends))
        asked, sends = step.next_ending(quiet, True, 10.0, 30.0)
        self.assertEqual((step.Ending(40.0), [term]), (asked, sends))
        waiting, sends = step.next_ending(asked, True, 20.0, 30.0)
        self.assertEqual((step.Ending(40.0), [term]), (waiting, sends), "a second signal does not move the deadline")
        killed, sends = step.next_ending(waiting, False, 40.0, 30.0)
        self.assertEqual((step.Ending(40.0, True), [kill]), (killed, sends))
        self.assertEqual((killed, []), step.next_ending(killed, False, 50.0, 30.0), "KILLed once")

    def test_no_grace_kills_at_once(self) -> None:
        self.assertEqual((step.Ending(5.0, True), [signal.SIGTERM, signal.SIGKILL]), step.next_ending(step.Ending(), True, 5.0, 0.0))

    def test_an_id_is_the_time_the_pid_and_a_roll(self) -> None:
        self.assertEqual("1796877391-79984-6052", step.new_id(1796877391.9, 79984, 6052))


class ReaperTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory("/")
        self.table = FakeProcesses()

    def record(self, name: str, pgid: int, script: str = "/runner/step.sh") -> None:
        self.files.write_text(f"{DIRECTORY}/{name}", f"{pgid} {script}\n")

    def reap(self) -> Tuple[List[str], bool]:
        return step.Reaper(self.table, self.files, DIRECTORY).reap()

    def test_nothing_recorded_nothing_to_do(self) -> None:
        self.assertEqual(([], True), self.reap())
        self.assertEqual([], self.table.sent)

    def test_a_recorded_group_is_termed_and_the_record_removed_with_a_warning(self) -> None:
        self.record("a", 500)
        self.table.alive_targets = {step.Target(500, True)}
        lines, gone = self.reap()
        self.assertEqual((["::warning::ending what a timed-out step left running (/runner/step.sh, process group 500)"], True), (lines, gone))
        self.assertEqual([(step.Target(500, True), signal.SIGTERM)], self.table.sent)
        self.assertEqual([], self.files.list(DIRECTORY))

    def test_a_record_whose_group_is_already_gone_says_nothing(self) -> None:
        self.record("a", 500)
        self.assertEqual(([], True), self.reap())
        self.assertEqual([], self.files.list(DIRECTORY))

    def test_a_daemon_that_left_the_group_is_ended_by_its_mark(self) -> None:
        self.record("a", 500)
        self.table.marks = {"a": [77]}
        self.table.alive_targets = {step.Target(77, False)}
        lines, gone = self.reap()
        self.assertEqual((1, True), (len(lines), gone))
        self.assertIn((step.Target(77, False), signal.SIGTERM), self.table.sent)

    def test_a_marked_process_in_the_recorded_group_gets_the_groups_term_and_no_second_one(self) -> None:
        # a TERM microseconds after the first reaches a shell before its trap has taken hold, and bash dies of it
        self.record("a", 500)
        member, group = step.Target(501, False), step.Target(500, True)
        self.table.alive_targets = {group, member}
        self.table.groups = {501: 500}
        self.table.marks = {"a": [501]}
        self.table.ignoring = {member}
        self.reap()
        self.assertEqual([(group, signal.SIGTERM)], [(t, s) for t, s in self.table.sent if s == signal.SIGTERM])

    def test_a_process_is_termed_once_however_many_passes_look_for_it(self) -> None:
        self.record("a", 500)
        daemon, group = step.Target(77, False), step.Target(500, True)
        self.table.alive_targets = {group, daemon}
        self.table.marks = {"a": [77]}
        self.table.ignoring = {daemon}
        self.reap()
        self.assertEqual(1, len([1 for t, s in self.table.sent if t == daemon and s == signal.SIGTERM]))
        self.assertEqual(1, len([1 for t, s in self.table.sent if t == daemon and s == signal.SIGKILL]))

    def test_a_process_that_appears_after_the_first_look_is_ended_on_a_later_pass(self) -> None:
        self.record("a", 500)
        self.table.alive_targets = {step.Target(500, True)}
        late = step.Target(88, False)
        original = self.table.sleep

        def sleep(seconds: float) -> None:
            original(seconds)
            self.table.alive_targets.add(late)
            self.table.marks = {"a": [88]}
        self.table.sleep = sleep  # type: ignore[method-assign]
        _, gone = self.reap()
        self.assertTrue(gone)
        self.assertIn((late, signal.SIGTERM), self.table.sent)

    def test_gone_takes_two_clean_looks_a_pass_apart(self) -> None:
        self.record("a", 500)
        self.table.alive_targets = {step.Target(500, True)}
        self.reap()
        self.assertEqual(1, self.table.sleeps, "a clean look, a pass, a clean look")

    def test_a_group_that_ignores_term_is_killed(self) -> None:
        self.record("a", 500)
        group = step.Target(500, True)
        self.table.alive_targets = {group}
        self.table.ignoring = {group}
        _, gone = self.reap()
        self.assertTrue(gone)
        self.assertEqual([signal.SIGTERM, signal.SIGKILL], [s for target, s in self.table.sent if target == group])
        self.assertEqual(step.TERM_PASSES + 1, self.table.sleeps, "all the TERM passes, then a clean look, a pass, a clean look")

    def test_a_survivor_of_kill_is_not_gone_and_the_records_go_anyway(self) -> None:
        self.record("a", 500)
        group = step.Target(500, True)
        self.table.alive_targets = {group}
        self.table.ignoring = {group}
        self.table.unkillable = {group}
        lines, gone = self.reap()
        self.assertEqual((1, False), (len(lines), gone))
        self.assertEqual([], self.files.list(DIRECTORY))

    def test_a_directory_that_is_not_there_is_nothing_recorded(self) -> None:
        self.files.remove_tree(DIRECTORY)
        self.assertEqual(([], True), self.reap())


if __name__ == "__main__":
    unittest.main()
