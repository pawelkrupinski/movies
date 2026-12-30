#!/usr/bin/env python3
"""scripts/stall-watch.sh `watch`, black-box: the no-progress watchdog run-script-tests and the pre-push hook start beside
a step. A step that makes no progress (no CPU in its process tree, no runnable process, no progress mark touched, no file
written in its log directory) for the bound's seconds is called STALLED: its label appended to the stalled file, the line
on stderr, its descendants ended (TERM, KILL ten seconds later). It ends itself when the root does, and at once on TERM,
leaving no stall-mark.* behind and nothing on stderr (run-script-tests appends that stderr to the test's own log).
Ported from stall-watch-test.sh and extended to every flag and output line its callers read; the same cases hold the
shell tool and its Python rewrite (cli_harness.tool_path)."""
from __future__ import annotations

import glob
import os
import signal
import subprocess
import sys
import threading
import unittest
import unittest.mock
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402

TOOL = cli_harness.tool_path("scripts/stall_watch.py", "scripts/stall-watch.sh")
SHELL_NAME = os.path.join(os.path.dirname(os.path.abspath(__file__)), "stall-watch")
FAST = {"KINOWO_STALL_POLL_SECONDS": "1"}
# a root that touches `$1` eight times, 0.75 s apart (six seconds of progress, a bound of three), says it finished,
# and then waits on nothing
TOUCHES = ('for i in 1 2 3 4 5 6 7 8; do %s; sleep 0.75; done; : > finished; exec sleep 300')


class StallWatchTest(cli_harness.ToolCase):
    TOOL = TOOL

    def root(self, *argv: str) -> "subprocess.Popen[bytes]":
        """A step the watchdog watches, in a session of its own, ended however the case ends."""
        proc = subprocess.Popen(list(argv), cwd=self.work, env=self.env(), start_new_session=True,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.addCleanup(self.end_group, proc)
        return proc

    @staticmethod
    def end_group(proc: "subprocess.Popen[bytes]") -> None:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except OSError:
            pass
        proc.wait()

    def sh(self, script: str) -> "subprocess.Popen[bytes]":
        return self.root("sh", "-c", script)

    def watch(self, *args: str, env: Optional[dict] = None) -> "subprocess.Popen[bytes]":
        """The watchdog running beside the case; its stderr in `err`."""
        err = open(self.path("err"), "wb")
        self.addCleanup(err.close)
        proc = subprocess.Popen([self.TOOL, "watch", *args], cwd=self.work, env=self.env({**FAST, "TMPDIR": self.work, **(env or {})}),
                                start_new_session=True, stdout=subprocess.DEVNULL, stderr=err)
        self.addCleanup(self.end_group, proc)
        return proc

    def stalled(self) -> bool:
        return os.path.exists(self.path("stalled")) and os.path.getsize(self.path("stalled")) > 0

    def await_stall(self, proc: "subprocess.Popen[bytes]") -> None:
        self.assertTrue(cli_harness.wait_until(self.stalled), self.read("err"))
        proc.wait(timeout=60)

    def marks(self) -> List[str]:
        return glob.glob(self.path("stall-mark.*"))

    def alive(self, pid_file: str) -> bool:
        """Whether the process the file names runs: one ended but not yet waited for by its parent (a zombie) is gone."""
        state = subprocess.run(["ps", "-o", "stat=", "-p", self.read(pid_file).strip()], capture_output=True, text=True)
        return bool(state.stdout.strip()) and not state.stdout.strip().startswith("Z")

    def test_it_calls_a_step_with_no_progress_stalled_and_ends_its_descendants(self) -> None:
        root = self.sh("sleep 300 & echo $! > child; wait; : > freed; exec sleep 300")
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("child"))))
        proc = self.watch(str(root.pid), "2", "the step x", self.path("stalled"))
        self.await_stall(proc)
        self.assertEqual(0, proc.returncode)
        self.assertEqual("the step x\n", self.read("stalled"))
        self.assertRegex(self.read("err"), r"^STALLED: the step x \(no progress for \d+s: no CPU in its processes, "
                                           r"no output, no progress mark\)\n$")
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("freed"))), "the child was not ended")
        self.assertIsNone(root.poll(), "the root itself is never ended")
        self.assertEqual([], self.marks())

    def test_a_root_without_descendants_is_called_stalled_too(self) -> None:
        root = self.root("sleep", "300")
        self.await_stall(self.watch(str(root.pid), "2", "lonely", self.path("stalled")))
        self.assertEqual("lonely\n", self.read("stalled"))
        self.assertIsNone(root.poll())

    def test_a_progress_mark_touched_keeps_the_step_alive(self) -> None:
        root = self.sh(TOUCHES % ": > progress")
        proc = self.watch(str(root.pid), "3", "marked", self.path("stalled"), self.path("progress"))
        self.await_stall(proc)
        self.assertTrue(os.path.exists(self.path("finished")), "stalled while its progress mark was still touched")

    def test_a_file_written_in_the_log_directory_keeps_the_step_alive(self) -> None:
        os.makedirs(self.path("logs"))
        root = self.sh(TOUCHES % "echo x >> logs/step.log")
        proc = self.watch(str(root.pid), "3", "logged", self.path("stalled"), self.path("progress"), self.path("logs"))
        self.await_stall(proc)
        self.assertTrue(os.path.exists(self.path("finished")), "stalled while its log was still written")

    def test_a_file_in_a_subdirectory_of_the_log_directory_is_no_progress(self) -> None:
        # written for as long as the step runs, so only that file's not counting can stall it: with eight writes and
        # then `finished`, the case raced six seconds, and a loaded machine (its `sleep`s runnable, waiting for a CPU:
        # progress by design) stalled it after them (Tool self-tests #594, macOS)
        os.makedirs(self.path("logs", "sub"))
        root = self.sh("while :; do echo x >> logs/sub/step.log; sleep 0.75; done")
        proc = self.watch(str(root.pid), "3", "nested", self.path("stalled"), self.path("progress"), self.path("logs"))
        self.await_stall(proc)
        self.assertEqual("nested\n", self.read("stalled"), "a nested file was counted as progress")

    def watch_by_name(self, python3: str, *argv: str, wrap: str = "", err: Optional[int] = None
                      ) -> "subprocess.Popen[bytes]":
        """The watchdog run as its callers run it (run-script-tests, the pre-push hook): `bash stall-watch.sh`, with
        the given python3 script first on PATH, its stderr in `err` (or the given stream)."""
        os.makedirs(self.path("shadow"))
        with open(self.path("shadow", "python3"), "w") as f:
            f.write(python3)
        os.chmod(self.path("shadow", "python3"), 0o755)
        if err is None:
            err = open(self.path("err"), "wb")
            self.addCleanup(err.close)
        env = self.env({**FAST, "TMPDIR": self.work, "PATH": self.path("shadow") + os.pathsep + os.environ["PATH"]})
        command = f'{wrap}exec bash "$0" "$@"'
        proc = subprocess.Popen(["bash", "-c", command, SHELL_NAME, *argv], cwd=self.work, env=env,
                                start_new_session=True, stdout=subprocess.DEVNULL, stderr=err)
        self.addCleanup(self.end_group, proc)
        return proc

    def test_a_hung_python3_first_on_path_never_hangs_the_watchdog_its_callers_run(self) -> None:
        # a python3 on PATH that answers `-c` and hangs on anything else -- pre-push-tools-test's hung check -- ran the
        # watchdog too (Tool self-tests #600)
        root = self.root("sleep", "300")
        proc = self.watch_by_name('#!/bin/sh\n[ "$1" = -c ] && exit 0\nexec sleep 86400\n',
                                  "watch", str(root.pid), "2", "shadowed", self.path("stalled"))
        self.await_stall(proc)
        self.assertEqual("shadowed\n", self.read("stalled"))

    def test_a_watchdog_ended_while_it_picks_its_python3_says_nothing(self) -> None:
        # run-script-tests ends the watchdog as soon as its test does, its stderr the test's log: ended while it picked
        # its python3, under a SIGPIPE ignored (GitHub's runners), the pick's `echo` into a gone `$(...)` wrote
        # "echo: write error: Broken pipe" into a log the test reads back (Tool self-tests #603). This python3 answers
        # the probe only after ending the watchdog (its session's leader) and so stands in for that kill.
        stub = '#!/bin/sh\n[ "$1" = -c ] || exit 3\nkill -TERM "$(ps -o pgid= -p $$ | tr -d " ")"\nsleep 1\necho stall-watch\n'
        root = self.root("sleep", "300")
        proc = self.watch_by_name(stub, "watch", str(root.pid), "2", "ended", self.path("stalled"),
                                  wrap="trap '' PIPE; ", err=subprocess.PIPE)
        self.addCleanup(proc.stderr.close)
        self.assertEqual(b"", proc.stderr.read(), "stderr, read until every process of the watchdog's is gone")

    def test_a_busy_process_is_progress(self) -> None:
        busy = "import time; end = time.time() + 6\nwhile time.time() < end: pass"
        root = self.root(sys.executable, "-c", f"import signal, subprocess, sys\n"
                         f"subprocess.run([sys.executable, '-c', {busy!r}])\n"
                         f"open('finished', 'w').close(); signal.pause()")
        self.await_stall(self.watch(str(root.pid), "3", "busy", self.path("stalled")))
        self.assertTrue(os.path.exists(self.path("finished")), "stalled while a process was computing")

    def test_it_ends_itself_when_the_root_does(self) -> None:
        root = self.sh("exit 0")
        root.wait()
        proc = self.watch(str(root.pid), "60", "gone", self.path("stalled"))
        proc.wait(timeout=60)
        self.assertEqual(0, proc.returncode)
        self.assertEqual("", self.read("err"))
        self.assertFalse(self.stalled())
        self.assertEqual([], self.marks())

    def test_a_term_ends_it_at_once_and_removes_its_mark(self) -> None:
        root = self.root("sleep", "300")
        proc = self.watch(str(root.pid), "600", "x", self.path("stalled"), env={"KINOWO_STALL_POLL_SECONDS": "30"})
        self.assertTrue(cli_harness.wait_until(lambda: bool(self.marks())), "no stall mark was made")
        proc.send_signal(signal.SIGTERM)
        proc.wait(timeout=30)
        self.assertEqual(0, proc.returncode)
        self.assertEqual("", self.read("err"))
        self.assertEqual([], self.marks())
        self.assertFalse(self.stalled())

    def test_the_shell_name_ended_while_it_picks_its_python3_says_nothing(self) -> None:
        # run-script-tests ends a quick test's watchdog at once; the probe for a python3 that answers had not finished,
        # and its echo into the dead parent's pipe wrote `echo: write error: Broken pipe` into the test's own log
        # (Linux floor run of run-script-tests-test.sh, now run_script_tests_test.py, "its whole log kept": expected `line 1|boom`)
        os.makedirs(self.path("slow"))
        with open(self.path("slow", "python3"), "w") as f:
            f.write('#!/bin/sh\nsleep 1\nexec %s "$@"\n' % sys.executable)
        os.chmod(self.path("slow", "python3"), 0o755)
        env = self.env({"TMPDIR": self.work, "PATH": self.path("slow") + os.pathsep + os.environ["PATH"]})
        proc = subprocess.Popen(["sh", "-c", 'trap "" PIPE; exec bash "$0" watch 1 60 x "$1"', SHELL_NAME, self.path("stalled")],
                                cwd=self.work, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                                stderr=subprocess.PIPE)
        threading.Event().wait(0.3)
        proc.terminate()
        threading.Event().wait(1.5)
        self.assertEqual("", proc.communicate()[1].decode())

    def test_a_watchdog_ended_as_it_starts_says_nothing_and_leaves_no_mark(self) -> None:
        # run-script-tests ends a quick test's watchdog the moment it starts, 0-60 ms in: no stderr, no stall-mark.*
        root = self.root("sleep", "300")
        errors = []
        for i in range(40):
            proc = subprocess.Popen([self.TOOL, "watch", str(root.pid), "60", "x", self.path("stalled")],
                                    cwd=self.work, env=self.env({"TMPDIR": self.work}), stdin=subprocess.DEVNULL,
                                    stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
            threading.Event().wait(i * 0.0015)
            proc.terminate()
            errors.append(proc.communicate()[1].decode())
        self.assertEqual([""] * 40, errors)
        self.assertEqual([], self.marks())
        self.assertFalse(self.stalled())

    def test_a_group_of_its_own_is_reported_and_ended_but_the_roots_own_group_is_not(self) -> None:
        child = ("import signal, subprocess\n"
                 "open('other', 'w').write(str(subprocess.Popen(['sleep', '300'], start_new_session=True).pid))\n"
                 "open('own', 'w').write(str(subprocess.Popen(['sleep', '300']).pid))\n"
                 "signal.pause()")
        root = self.root(sys.executable, "-c", child)
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("own"))
                                               and os.path.getsize(self.path("own")) > 0))
        proc = self.watch(str(root.pid), "2", "grouped", self.path("stalled"), env={"KINOWO_STALL_GROUPS": "1"})
        self.await_stall(proc)
        self.assertIn("stall report: process group", self.read("err"))
        self.assertIn("STALLED: grouped (no progress for", self.read("err"))
        self.assertTrue(cli_harness.wait_until(lambda: not self.alive("other")), "its group's process was not ended")
        self.assertTrue(self.alive("own"), "the root's own group was ended")

    def test_without_the_groups_flag_every_descendant_is_ended(self) -> None:
        child = ("import signal, subprocess\n"
                 "open('own', 'w').write(str(subprocess.Popen(['sleep', '300']).pid))\n"
                 "signal.pause()")
        root = self.root(sys.executable, "-c", child)
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("own"))
                                               and os.path.getsize(self.path("own")) > 0))
        self.await_stall(self.watch(str(root.pid), "2", "plain", self.path("stalled")))
        self.assertTrue(cli_harness.wait_until(lambda: not self.alive("own")), "the descendant was not ended")
        self.assertNotIn("stall report", self.read("err"))

    def test_a_descendant_that_ignores_term_is_killed_ten_seconds_later(self) -> None:
        stubborn = 'trap "" TERM; echo $$ > stubborn; while :; do sleep 1; done'
        root = self.sh(f"sh -c '{stubborn}' & wait; exec sleep 300")
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("stubborn"))
                                               and os.path.getsize(self.path("stubborn")) > 0))
        proc = self.watch(str(root.pid), "2", "stubborn", self.path("stalled"))
        self.await_stall(proc)
        self.assertEqual(0, proc.returncode)
        self.assertFalse(self.alive("stubborn"), "the watchdog ended before the descendant was killed")
        self.assertIsNone(root.poll(), "the root is never ended")

    def test_a_watchdog_ended_while_it_waits_to_kill_kills_what_is_left(self) -> None:
        # Tool self-tests #663: the hook ends the watchdog as soon as the check returns, which a stall's own TERM
        # brings about within milliseconds; the descendants still there must not outlive the watchdog's end
        stubborn = 'trap "" TERM; echo $$ > stubborn; while :; do sleep 1; done'
        root = self.sh(f"sh -c '{stubborn}' & wait; exec sleep 300")
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("stubborn"))
                                               and os.path.getsize(self.path("stubborn")) > 0))
        proc = self.watch(str(root.pid), "2", "stubborn", self.path("stalled"))
        self.assertTrue(cli_harness.wait_until(self.stalled), self.read("err"))
        proc.send_signal(signal.SIGTERM)
        proc.wait(timeout=5)
        self.assertTrue(cli_harness.wait_until(lambda: not self.alive("stubborn"), bound=3),
                        "a descendant outlived the watchdog's end")

    def test_a_missing_argument_is_a_usage_error(self) -> None:
        done = self.run_tool("watch", "1", "2", "label")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("usage: stall-watch.sh watch <root pid> <seconds> <label> <stalled file> [<progress file>] "
                      "[<dir>]", done.stderr)

    def test_no_subcommand_prints_the_header_as_help_and_fails(self) -> None:
        for args in ([], ["nonsense"]):
            done = self.run_tool(*args)
            self.assertEqual(2, done.code, done.output)
            self.assertIn("A NO-PROGRESS bound: a step is ended once it has made no progress for N seconds",
                          done.stdout)
            self.assertIn("scripts/stall-watch.sh watch <root pid> <seconds> <label> <stalled file>", done.stdout)


class SwallowedStopTest(unittest.TestCase):
    """Python ignores an exception raised while an object is being deallocated, the stop's SystemExit too."""

    def test_a_term_landing_in_a_deallocator_still_ends_it_silently_through_its_finally_clauses(self) -> None:
        # 2026-12-31: a watchdog so ended wrote "Exception ignored while calling deallocator" and watched on
        script = ("import os, signal, sys, threading\n"
                  "sys.path.insert(0, sys.argv[1])\n"
                  "import stall_watch\n"
                  "class Dying:\n"
                  "    def __del__(self):\n"
                  "        os.kill(os.getpid(), signal.SIGTERM)\n"
                  "        sum(range(10))\n"
                  "stall_watch.end_on_signals()\n"
                  "try:\n"
                  "    dying = Dying()\n"
                  "    del dying\n"
                  "    threading.Event().wait(10)\n"
                  "    print('watched on')\n"
                  "finally:\n"
                  "    print('unwound')\n")
        ended = subprocess.run([sys.executable, "-B", "-c", script, os.path.dirname(os.path.abspath(__file__))],
                               capture_output=True, text=True, timeout=60)
        self.assertEqual(("unwound\n", "", 0), (ended.stdout, ended.stderr, ended.returncode))


class EndAllTest(unittest.TestCase):
    """stall_watch.end_all in process: the watchdog's caller ends it with a TERM at any moment of its sweep."""

    def test_a_term_arriving_between_two_kills_still_ends_every_descendant(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import stall_watch
        children = [subprocess.Popen(["sleep", "300"]) for _ in range(2)]
        for child in children:
            self.addCleanup(child.wait)
            self.addCleanup(lambda c=child: c.poll() is None and c.kill())
        previous = signal.signal(signal.SIGTERM, stall_watch.stop)
        self.addCleanup(signal.signal, signal.SIGTERM, previous)
        real_kill, sent = os.kill, []

        def kill_then_ended(pid: int, signum: int) -> None:
            real_kill(pid, signum)
            if signum == signal.SIGTERM and not sent:
                sent.append(pid)
                real_kill(os.getpid(), signal.SIGTERM)  # the caller's TERM, landing right after the first descendant's

        with unittest.mock.patch.object(stall_watch.os, "kill", kill_then_ended):
            with self.assertRaises(SystemExit):
                stall_watch.end_all([c.pid for c in children], ManualClock())
        for child in children:
            self.assertTrue(cli_harness.wait_until(lambda c=child: c.poll() is not None, bound=3),
                            f"{child.pid} outlived the watchdog's end")


class DecisionsTest(unittest.TestCase):
    """What the watchdog decides from what it read: no process, no file."""

    def setUp(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import stall_watch
        self.sw = stall_watch

    def test_progress_is_the_first_poll_enough_cpu_a_runnable_process_or_a_write(self) -> None:
        self.assertTrue(self.sw.progressed(None, {}, 100, False, False))
        self.assertTrue(self.sw.progressed({1: 50}, {1: 150}, 100, False, False))
        self.assertFalse(self.sw.progressed({1: 50}, {1: 149}, 100, False, False))
        self.assertTrue(self.sw.progressed({1: 50}, {1: 50}, 100, True, False))
        self.assertTrue(self.sw.progressed({1: 50}, {1: 50}, 100, False, True))

    def test_the_cpu_of_children_that_came_and_went_counts_but_the_shell_loop_of_sleeps_does_not(self) -> None:
        # pid 1 ended having used 300 centis, pid 3 was first seen with 500: both are CPU the tree did
        self.assertTrue(self.sw.progressed({1: 300, 2: 10}, {2: 30, 3: 500}, 100, False, False))
        self.assertTrue(self.sw.progressed({1: 10}, {1: 12, 3: 120}, 100, False, False))  # a short python child, seen once
        self.assertTrue(self.sw.progressed({1: 10, 2: 120}, {1: 12}, 100, False, False))  # one that ended after using 120
        # a `sleep 1` loop forks all day on almost no CPU
        self.assertFalse(self.sw.progressed({1: 10, 2: 0}, {1: 12, 3: 0}, 100, False, False))
        # a tree that sleeps forever: the same processes, no CPU
        self.assertFalse(self.sw.progressed({1: 10, 2: 5}, {1: 10, 2: 5}, 100, False, False))

    def test_a_poll_loop_on_a_fake_process_table_calls_a_churning_tree_alive_and_an_idle_one_stalled(self) -> None:
        def quiet_after_polls(tables: list) -> int:
            last, quiet = None, 0
            for now in tables:
                moved = self.sw.progressed(last, now, 100, False, False)
                quiet = self.sw.quiet_after(quiet, 30, moved)
                last = now
            return quiet
        churn = [{1: 2 * i, 100 + i: 60} for i in range(1, 21)]  # a CPU-burning child a poll, each gone by the next
        sleeps = [{1: 2 * i, 100 + i: 0} for i in range(1, 21)]  # a `sleep 1` loop: children without CPU
        idle = [{1: 10, 2: 5}] * 20
        self.assertFalse(self.sw.stalled(False, quiet_after_polls(churn), 90))
        self.assertTrue(self.sw.stalled(False, quiet_after_polls(idle), 90))
        self.assertTrue(self.sw.stalled(False, quiet_after_polls(sleeps), 90))

    def test_no_path_named_is_nothing_written(self) -> None:
        self.assertFalse(self.sw.written_since("", 0, lambda path, mark: True))
        self.assertTrue(self.sw.written_since("/p", 0, lambda path, mark: True))

    def test_quiet_grows_by_the_poll_rounded_and_a_move_resets_it(self) -> None:
        self.assertEqual(31, self.sw.quiet_after(1, 30, False))
        self.assertEqual(0, self.sw.quiet_after(90, 30, True))

    def test_the_watchdogs_own_processes_and_the_root_are_not_watched(self) -> None:
        self.assertEqual([12, 14], self.sw.watched_pids([10, 11, 12, 13, 14], {11, 13}))
        self.assertEqual([], self.sw.watched_pids([10], set()))

    def test_stalled_needs_no_move_and_a_quiet_as_long_as_the_bound(self) -> None:
        self.assertTrue(self.sw.stalled(False, 90, 90))
        self.assertFalse(self.sw.stalled(False, 89, 90))
        self.assertFalse(self.sw.stalled(True, 900, 90))

    def test_the_other_groups_and_their_pids_leave_out_the_roots_own_group(self) -> None:
        listed = "  11   10\n  12   20\n  13   20\n  14   30\n  garbage\n"
        self.assertEqual(([20, 30], [12, 13, 14]), self.sw.groups_apart("10", listed))

    def test_no_pids_have_no_other_groups_and_ask_ps_nothing(self) -> None:
        self.assertEqual(([], []), self.sw.other_groups(1, []))


class AliveOfTest(unittest.TestCase):
    def test_the_pids_flagged_alive_are_kept_in_order(self) -> None:
        import stall_watch
        self.assertEqual([1, 3], stall_watch.alive_of([1, 2, 3], [True, False, True]))


if __name__ == "__main__":
    unittest.main()
