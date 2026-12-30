"""How a check's end is read and said (pre_push_checks): its status and stall note become one outcome, said as the shell hook
said it and kept in the loop's lists; a skipped check is said, not run. Over values and a recording `Say`.
Run: python3 scripts/lib/pre_push_hook/pre_push_checks_test.py"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from typing import List, MutableMapping, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook import pre_push_checks as checks  # noqa: E402
from pre_push_hook.plan.pre_push_repo import Recorded  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402


class Starting:
    """The check loop's starter: every check ends with the same status."""
    state: dict = {}

    def __init__(self, code: int, holds: bool = True) -> None:
        self.code, self.holds, self.started = code, holds, []  # type: int, bool, List[str]
        self.outputs = []  # type: List[Optional[str]]
        self.environments = []  # type: List[Optional[dict]]

    def begin(self, check: str, env: Optional[dict] = None,
              output: Optional[str] = None) -> "Optional[subprocess.Popen[bytes]]":
        self.started.append(check)
        self.outputs.append(output)
        self.environments.append(env)
        return machine.spawn(["sh", "-c", f"exit {self.code}"]) if self.holds else None

    def stop_all(self) -> None:
        pass


class OutcomeTest(unittest.TestCase):
    def test_status_zero_is_ok_a_stall_note_a_stall_and_anything_else_a_failure(self) -> None:
        self.assertEqual(checks.Outcome.OK, checks.outcome_of(0, "a note"))
        self.assertEqual(checks.Outcome.STALLED, checks.outcome_of(75, "no progress"))
        self.assertEqual(checks.Outcome.FAILED, checks.outcome_of(1, ""))

    def test_the_variables_a_check_adds_go_over_the_runs_own(self) -> None:
        class Capturing(checks.Processes):
            def started(self, argv: Sequence[str], env: MutableMapping[str, str]) -> "subprocess.Popen[bytes]":
                self.seen = dict(env)
                return machine.spawn(["true"])

        run = Capturing("/h/hook", Files.in_memory(), {"A": "1"}, "/", "/state", names=["lint"])
        machine.waited(run.begin("lint", {"A": "2", "B": "3"}), None)  # type: ignore[arg-type]
        self.assertEqual({"A": "2", "B": "3"}, run.seen)
        machine.waited(run.begin("lint"), None)  # type: ignore[arg-type]
        self.assertEqual({"A": "1"}, run.seen)
        self.assertIsNone(run.begin("nothing"))  # a name no module holds starts nothing


class SettleTest(unittest.TestCase):
    def loop(self, baseline: str = "") -> checks.Loop:
        tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, tmp)
        self.tmp = tmp
        return checks.Loop(Starting(0), Recorded(), Files(LocalDisk(), tmp), tmp, {}, tmp, "stall-watch", "1200", baseline)

    def texts(self, loop: checks.Loop) -> List[str]:
        return [text for _, text, _ in loop.say.lines]  # type: ignore[attr-defined]

    def test_a_check_output_is_captured_only_under_a_known_red_baseline(self) -> None:
        plain, red = self.loop(), self.loop("baseline")
        checks.run_one(plain, "lint")
        checks.run_one(red, "lint")
        self.assertEqual([None], plain.checks.outputs)  # type: ignore[attr-defined]
        self.assertEqual([f"{self.tmp}/output.lint"], red.checks.outputs)  # type: ignore[attr-defined]

    def test_a_check_run_beside_another_loop_is_captured_and_gets_the_loops_variables(self) -> None:
        loop = self.loop()
        loop.captured, loop.extra_env = True, {"RUN_SCRIPT_TESTS_TREE_CHECK": "0"}
        checks.run_one(loop, "lint")
        self.assertEqual([f"{self.tmp}/output.lint"], loop.checks.outputs)  # type: ignore[attr-defined]
        self.assertEqual("0", loop.checks.environments[0]["RUN_SCRIPT_TESTS_TREE_CHECK"])  # type: ignore[attr-defined]

    def test_a_name_no_module_holds_is_a_failed_check(self) -> None:
        loop = self.loop()
        loop.checks = Starting(0, holds=False)  # type: ignore[assignment]
        checks.run_one(loop, "ghost")
        self.assertEqual(["ghost"], loop.failed)

    def test_an_ok_check_is_said_and_marked(self) -> None:
        loop = self.loop()
        checks.settle(loop, "lint", 0, 3, 100.0, f"{self.tmp}/none", None)
        self.assertEqual(["lint ok (3s)", "STEP lint END 100.0 ok"], self.texts(loop))
        self.assertEqual([], loop.failed)

    def test_a_stalled_check_is_failed_and_stalled_with_the_watchdog_s_note(self) -> None:
        loop = self.loop()
        with open(f"{self.tmp}/stalled.lint", "w") as note:
            note.write("no CPU\nno output\n")
        checks.settle(loop, "lint", 75, 9, 5.0, f"{self.tmp}/stalled.lint", None)
        self.assertEqual(["pre-push STALLED: lint (no progress for 1200s: no CPU;no output; ended after 9s)\n",
                          "STEP lint END 5.0 STALLED"], self.texts(loop))
        self.assertEqual((["lint"], ["lint"]), (loop.failed, loop.stalled))

    def test_a_failed_check_is_failed_and_marked(self) -> None:
        loop = self.loop()
        checks.settle(loop, "lint", 1, 2, 7.0, f"{self.tmp}/none", None)
        self.assertEqual(["lint FAILED (2s)", "STEP lint END 7.0 FAILED"], self.texts(loop))
        self.assertEqual(([], ["lint"]), (loop.stalled, loop.failed))

    def test_a_skipped_check_is_said_and_never_started(self) -> None:
        loop = self.loop()
        checks.run_all(loop, ["a", "b"], ["a"])
        self.assertEqual(["a SKIPPED (PREPUSH_SKIP)"], [t for t in self.texts(loop) if "SKIPPED" in t])
        self.assertEqual(["b"], loop.checks.started)  # type: ignore[attr-defined]


if __name__ == "__main__":
    unittest.main()
