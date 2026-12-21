#!/usr/bin/env python3
"""scripts/ci/bounded-step.sh, black-box, the way a workflow drives it: a step script that SOURCES it (`. scripts/ci/bounded-step.sh`
as its first line), run as the runner runs it (`bash --noprofile --norc -eo pipefail <file>`), finishing, failing, being
signalled and "timing out" (the runner giving up while the step's processes run on), and `bounded-step.sh --reap` after it.
Passed unchanged on the bash implementation and on the sourced stub that hands the step to scripts/ci/bounded_step.py.
The Linux-only cases (a daemon that left the group, found by its BOUNDED_STEP mark in /proc) are skipped elsewhere.
Run: python3 scripts/ci/bounded_step_test.py"""
from __future__ import annotations

import os
import re
import shlex
import shutil
import signal
import subprocess
import sys
import time
import unittest
from typing import Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "lib"))
from harness import cli_harness  # noqa: E402
from harness.cli_harness import Done, ToolCase  # noqa: E402
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import bounded_step  # noqa: E402

WRAPPER = os.path.join(cli_harness.ROOT, "scripts/ci/bounded-step.sh")
RUNNER_BASH = ["bash", "--noprofile", "--norc", "-eo", "pipefail"]
FOREVER = "while :; do sleep 1; done"
ON_LINUX = os.path.exists("/proc/self/environ") and shutil.which("setsid") is not None


class StepCase(ToolCase):
    TOOL = WRAPPER

    def setUp(self) -> None:
        super().setUp()
        self.temp = self.path("temp")
        os.makedirs(self.temp)
        self.started: List["subprocess.Popen[bytes]"] = []
        self.addCleanup(self.end_leftovers)

    def end_leftovers(self) -> None:
        subprocess.run(["pkill", "-f", self.work], capture_output=True)  # this case's own processes: every one names its scratch directory
        for proc in self.started:
            try:
                proc.wait(timeout=30)
            except subprocess.TimeoutExpired:
                proc.kill()

    def step(self, body: str) -> str:
        """A step script: sources the wrapper, then `body`."""
        return self.write(f"step-{len(os.listdir(self.work))}.sh", f". {shlex.quote(WRAPPER)}\n{body}\n")

    def environment(self, extra: Optional[Dict[str, Optional[str]]] = None) -> Dict[str, str]:
        return self.env({"RUNNER_TEMP": self.temp, **(extra or {})})

    def run_step(self, file: str, *args: str, shell: Optional[List[str]] = None, extra: Optional[Dict[str, Optional[str]]] = None) -> Done:
        return cli_harness.run_bounded([*(shell or RUNNER_BASH), file, *args], env=self.environment(extra), cwd=self.work, stdin=None, bound=120)

    def start_step(self, file: str, extra: Optional[Dict[str, Optional[str]]] = None) -> "subprocess.Popen[bytes]":
        """The step as the runner runs it, left running: stdout and stderr to files, so nothing waits on its processes."""
        with open(self.path("step.out"), "ab") as out:
            proc = subprocess.Popen([*RUNNER_BASH, file], env=self.environment(extra), cwd=self.work, stdin=subprocess.DEVNULL,
                                    stdout=out, stderr=subprocess.STDOUT, start_new_session=True)
        self.started.append(proc)
        return proc

    def reap(self, extra: Optional[Dict[str, Optional[str]]] = None) -> Done:
        return cli_harness.run_bounded(["bash", WRAPPER, "--reap"], env=self.environment(extra), cwd=self.work, stdin=None, bound=120)

    def records(self) -> List[str]:
        directory = os.path.join(self.temp, "bounded-steps")
        return sorted(os.listdir(directory)) if os.path.isdir(directory) else []

    def wait_for(self, condition, what: str) -> None:
        self.assertTrue(cli_harness.wait_until(condition), f"never: {what}")

    def pid_in(self, name: str) -> int:
        self.wait_for(lambda: os.path.exists(self.path(name)) and self.read(name).strip() != "", f"{name} written")
        return int(self.read(name).strip())

    @staticmethod
    def gone(pid: int) -> bool:
        return not cli_harness.alive(pid)

    def background_loop(self, pid_file: str, prefix: str = "") -> str:
        return f"{prefix}bash -c '{FOREVER}' '{self.work}' > /dev/null 2>&1 & echo $! > '{self.path(pid_file)}'"


class FinishingStepTest(StepCase):
    def test_a_passing_step_runs_its_body_once_and_leaves_no_record(self):
        done = self.run_step(self.step(f"echo ran-once >> '{self.path('ran')}'; echo out; echo err >&2; exit 0"))
        self.assertEqual((0, "out\n", "err\n"), (done.code, done.stdout, done.stderr))
        self.assertEqual("ran-once\n", self.read("ran"))
        self.assertEqual([], self.records())

    def test_a_failing_step_keeps_its_exit_status(self):
        done = self.run_step(self.step("exit 7"))
        self.assertEqual(7, done.code, done.output)
        self.assertEqual([], self.records())

    def test_the_steps_arguments_reach_the_script_it_runs_again(self):
        done = self.run_step(self.step('echo "$#:$1:$2:$0"'), "a", "b c")
        self.assertEqual(0, done.code, done.output)
        self.assertTrue(done.stdout.startswith("2:a:b c:"), done.stdout)
        self.assertTrue(done.stdout.strip().endswith(".sh"), done.stdout)

    def test_the_bounded_run_is_marked_and_recorded_while_it_runs(self):
        record = f"$RUNNER_TEMP/bounded-steps/$BOUNDED_STEP"
        done = self.run_step(self.step(f'echo "$BOUNDED_STEP"; cat "{record}"; echo "$$ $0"'))
        lines = done.stdout.splitlines()
        self.assertEqual(0, done.code, done.output)
        self.assertRegex(lines[0], r"^[0-9]+-[0-9]+-[0-9]+$")
        self.assertEqual(lines[2], lines[1], "the record is `<the group's pid> <the script>`")

    def test_under_bash_e_a_pipelines_last_command_decides_as_unbounded(self):
        done = self.run_step(self.step("false | true; echo reached"), shell=["bash", "--noprofile", "--norc", "-e"])
        self.assertEqual((0, "reached\n"), (done.code, done.stdout))

    def test_under_pipefail_a_failing_pipeline_still_ends_the_step(self):
        done = self.run_step(self.step("false | true; echo reached"))
        self.assertEqual((1, ""), (done.code, done.stdout))

    def test_a_step_run_with_no_errexit_keeps_going_past_a_failure(self):
        done = self.run_step(self.step("false; echo reached"), shell=["bash", "--noprofile", "--norc"])
        self.assertEqual((0, "reached\n"), (done.code, done.stdout))

    def test_a_background_daemon_of_a_finished_step_survives_the_next_reap(self):
        self.assertEqual(0, self.run_step(self.step(self.background_loop("daemon"))).code)
        daemon = self.pid_in("daemon")
        done = self.reap()
        self.assertEqual((0, "", ""), (done.code, done.stdout, done.stderr))
        self.assertTrue(cli_harness.alive(daemon))
        os.kill(daemon, signal.SIGKILL)


class TimedOutStepTest(StepCase):
    def hung(self) -> "subprocess.Popen[bytes]":
        proc = self.start_step(self.step(self.background_loop("child") + f"; {FOREVER}"))
        self.pid_in("child")
        self.wait_for(lambda: len(self.records()) == 1, "the step's record")
        return proc

    def test_a_step_still_running_holds_a_record_the_reap_ends_it_by(self):
        proc = self.hung()
        child = self.pid_in("child")
        record = self.read(os.path.join("temp", "bounded-steps", self.records()[0]))
        group, script = record.split(" ", 1)
        done = self.reap()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(f"::warning::ending what a timed-out step left running ({script.strip()}, process group {group})\n", done.stdout)
        self.wait_for(lambda: self.gone(child), "the step's child ended")
        proc.wait(timeout=60)
        self.assertEqual([], self.records())

    def test_the_next_bounded_step_ends_what_the_previous_one_left_before_it_runs(self):
        self.hung()
        child = self.pid_in("child")
        done = self.run_step(self.step("true"))
        self.assertEqual(0, done.code, done.output)
        self.assertTrue(self.gone(child))

    @unittest.skipUnless(ON_LINUX, "reads /proc")
    def test_a_daemon_that_left_the_group_is_ended_by_its_bounded_step_mark(self):
        self.start_step(self.step(self.background_loop("child", "setsid ") + f"; {FOREVER}"))
        child = self.pid_in("child")
        self.assertEqual(0, self.reap().code)
        self.wait_for(lambda: self.gone(child), "the daemon ended")

    @unittest.skipUnless(ON_LINUX, "reads /proc")
    def test_a_daemon_that_leaves_the_group_while_the_reap_runs_is_ended_too(self):
        # One look at the marks, taken at the TERM, misses what is mid-exec then or starts a moment later (Tool
        # self-tests #2866): the step's shell answers TERM by starting one a second later, after that first look and
        # before the group is gone; its later TERMs are a no-op and its waits carry no mark. The waits IGNORE TERM
        # (`trap '' TERM`, which their processes inherit), not only drop the mark: between its fork and its exec, `env -u`
        # still carries the step's mark, the reap's TERM ended it there, and the runner's errexit (`bash -e`) ended the
        # trap at that 143 before it started the daemon (9 in 40 runs at 2 CPUs, the precheck's #48861076101). The daemon
        # is started with TERM caught again (`trap : TERM`), so it ends at the reap's TERM, its default.
        body = (f"trap \"trap '' TERM; env -u BOUNDED_STEP sleep 1; trap : TERM; setsid bash -c '{FOREVER}' '{self.work}' & "
                f"echo \\$! > '{self.path('child')}'; trap '' TERM; env -u BOUNDED_STEP sleep 0.5; exit 0\" TERM\n"
                f"echo started > '{self.path('late')}'; sleep 86400 & wait $!")
        self.start_step(self.step(body))
        self.wait_for(lambda: os.path.exists(self.path("late")) and len(self.records()) == 1, "the late step started")
        self.assertEqual(0, self.reap().code)
        self.assertTrue(os.path.exists(self.path("child")), "the step's TERM trap never started its daemon")
        self.assertTrue(self.gone(int(self.read("child").strip())), "the daemon outlived the reap")


class SignalledStepTest(StepCase):
    def test_a_term_to_the_wrapper_ends_the_step_group_and_the_wrapper_exits_with_the_steps_status(self):
        wrapper = self.start_step(self.step(f"trap 'echo termed > \"{self.path('termed')}\"; exit 3' TERM\necho ready > '{self.path('ready')}'\n{FOREVER}"))
        self.wait_for(lambda: os.path.exists(self.path("ready")), "the step trapped TERM")
        os.kill(wrapper.pid, signal.SIGTERM)
        self.assertEqual(3, wrapper.wait(timeout=60))
        self.assertEqual("termed\n", self.read("termed"))
        self.assertEqual([], self.records())

    def test_an_int_ends_a_step_that_does_not_trap_it_with_130(self):
        wrapper = self.start_step(self.step(f"echo ready > '{self.path('ready')}'; sleep 600 & wait $!"))
        self.wait_for(lambda: os.path.exists(self.path("ready")), "the step is waiting")
        os.kill(wrapper.pid, signal.SIGINT)
        self.assertIn(wrapper.wait(timeout=60), (130, 143))

    def test_a_step_ignoring_term_is_killed_after_the_grace_the_wrapper_ending_with_it(self):
        wrapper = self.start_step(self.step(f"trap '' TERM; echo $$ > '{self.path('stubborn')}'; while :; do sleep 100; done"),
                                  {"BOUNDED_STEP_GRACE": "2"})
        stubborn = self.pid_in("stubborn")
        os.kill(wrapper.pid, signal.SIGTERM)
        self.assertNotEqual(0, wrapper.wait(timeout=60))
        self.wait_for(lambda: self.gone(stubborn), "the step ended")
        self.assertEqual([], self.records(), "a step killed after the grace leaves no record")

    def test_a_signal_landing_as_the_step_starts_ends_the_step_too(self):
        # the wrapper used to die of it, leaving the step running (Tool self-tests #989): a TERM at any moment from the
        # start on ends the wrapper as signalled and the step with it, however early it lands
        for delay in (0.0, 0.01, 0.03, 0.06, 0.1, 0.2, 0.4):
            with self.subTest(delay=delay):
                step = self.step(f"trap '' TERM; echo $$ > '{self.path('early')}'; while :; do sleep 100; done")
                wrapper = self.start_step(step, {"BOUNDED_STEP_GRACE": "1"})
                time.sleep(delay)
                os.kill(wrapper.pid, signal.SIGTERM)
                code = wrapper.wait(timeout=60)
                self.assertTrue(code < 0 or code > 128, f"exit {code}")
                self.wait_for(lambda: subprocess.run(["pgrep", "-f", step], capture_output=True).returncode != 0, "nothing of the step runs on")
                self.assertEqual([], self.records())


class ReapCommandTest(StepCase):
    def test_nothing_recorded_the_reap_exits_0_saying_nothing(self):
        done = self.reap()
        self.assertEqual((0, "", ""), (done.code, done.stdout, done.stderr))

    def test_an_unknown_argument_is_a_usage_error(self):
        done = cli_harness.run_bounded(["bash", WRAPPER, "--nope"], env=self.environment(), cwd=self.work, stdin=None)
        self.assertEqual((2, ""), (done.code, done.stdout))
        self.assertEqual("usage: . scripts/ci/bounded-step.sh (first line of a step) | scripts/ci/bounded-step.sh --reap\n", done.stderr)

    def test_with_no_runner_temp_the_records_go_under_tmpdir(self):
        # the record is written once the step runs (it holds the step's pid), so the step waits for it before it looks: an
        # `ls` as its first command lost that race on a loaded runner (Tool self-tests #1035)
        waits = 'n=0; while [ -z "$(ls "$TMPDIR/bounded-steps" 2>/dev/null)" ] && [ $n -lt 200 ]; do n=$((n + 1)); sleep 0.05; done; '
        done = self.run_step(self.step(waits + 'echo "$RUNNER_TEMP:$TMPDIR"; ls "$TMPDIR/bounded-steps" | wc -l'),
                             extra={"RUNNER_TEMP": None, "TMPDIR": self.path("tmp")})
        self.assertEqual(0, done.code, done.output)
        self.assertTrue(re.fullmatch(r":" + re.escape(self.path("tmp")) + r"\n\s*1\n", done.stdout), done.stdout)


class RecordFirstTest(StepCase):
    def test_the_step_starts_only_once_its_record_is_written(self):
        # Tool self-tests #1149: the step was spawned BEFORE its record was written, so a step reading it at once (or a
        # timeout landing in between, leaving nothing to reap) found none. The record is written late here: only once
        # the step has run (an ungated step writes `seen` at once), or a second has passed with it held at its gate.
        sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
        import bounded_step
        written = bounded_step.record

        def late(*args, **kwargs) -> None:
            cli_harness.wait_until(lambda: os.path.exists(self.path("seen")), bound=1)
            written(*args, **kwargs)
        script = self.write("reads.sh", 'cat "$RUNNER_TEMP/bounded-steps/$BOUNDED_STEP" > "$1"\n')
        bounded_step.record = late
        try:
            code = bounded_step.run(True, True, script, [self.path("seen")], self.environment())
        finally:
            bounded_step.record = written
        self.assertEqual(0, code)
        self.assertRegex(self.read("seen"), r"^[0-9]+ .*reads\.sh\n$")


class ReapHelpersTest(unittest.TestCase):
    def test_lines_each_end_a_line_and_the_exit_code_and_grace_follow_the_values(self) -> None:
        self.assertEqual("a\nb\n", bounded_step.joined_lines(["a", "b"]))
        self.assertEqual((0, 1), (bounded_step.reap_exit_code(True), bounded_step.reap_exit_code(False)))
        self.assertEqual(2.5, bounded_step.grace_seconds({"BOUNDED_STEP_GRACE": "2.5"}))
        self.assertEqual(bounded_step.DEFAULT_GRACE, bounded_step.grace_seconds({}))


if __name__ == "__main__":
    unittest.main()
