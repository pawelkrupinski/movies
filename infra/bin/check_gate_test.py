#!/usr/bin/env python3
"""infra/bin/check's file reads, over in-memory Files and a scripted Runner: the output a step's command logged, the
plists the plist step finds, the dashboard's dependency test and the missing test/ script paths. The gate's whole run
is check_test.py's, black-box."""
from __future__ import annotations

import io
import os
import sys
import unittest
from typing import List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                                "scripts", "lib"))
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402

import check_steps  # noqa: E402
from check_gate import Gate, nix_bin  # noqa: E402

INFRA = "/checkout/infra"


class LoggingRunner:
    """A Runner whose every command logs `says` into its log file (through `files`) and answers `code`."""

    def __init__(self, files: Files, says: str = "", code: int = 0) -> None:
        self.files, self.says, self.code = files, says, code
        self.commands: List[Command] = []

    def run(self, command: Command) -> int:
        self.commands.append(command)
        if command.log and command.log != os.devnull:
            self.files.write_text(command.log, self.says)
        return self.code

    def capture(self, command: Command) -> Captured:
        self.commands.append(command)
        return Captured(self.code, self.says, "")


def gate_over(files: Files, runner: LoggingRunner) -> tuple[Gate, io.StringIO]:
    out = io.StringIO()
    return Gate(runner, {}, INFRA, files, out), out


def argv_of(runner: LoggingRunner) -> Sequence[Sequence[str]]:
    return [c.argv for c in runner.commands]


class GateTest(unittest.TestCase):
    def test_output_is_what_the_command_logged_in_its_scratch_directory(self) -> None:
        files = Files.in_memory()
        gate, _ = gate_over(files, LoggingRunner(files, "caf\xe9 out\n", 3))
        self.assertEqual(gate.output(["x"]), (3, "caf\xe9 out\n"))

    def test_nix_bin_runs_nix_path_in_the_infra_directory(self) -> None:
        runner = LoggingRunner(Files.in_memory(), "/nix/bin\n")
        self.assertEqual(nix_bin(runner, {}, INFRA), "/nix/bin")
        self.assertEqual(runner.commands[0].cwd, INFRA)


class StepsTest(unittest.TestCase):
    def test_plist_step_checks_each_plist_of_the_dashboard_by_its_relative_name(self) -> None:
        files = Files.in_memory()
        files.write_text(f"{INFRA}/version-dashboard/b.plist", "")
        files.write_text(f"{INFRA}/version-dashboard/a.plist", "")
        files.write_text(f"{INFRA}/version-dashboard/index.ts", "")
        runner = LoggingRunner(files)
        gate, out = gate_over(files, runner)
        check_steps.plist_syntax(gate)
        self.assertEqual([a[-1] for a in argv_of(runner)], ["version-dashboard/a.plist", "version-dashboard/b.plist"])
        self.assertIn("  ok  version-dashboard/b.plist\n", out.getvalue())

    def test_plist_step_without_a_dashboard_directory_checks_nothing(self) -> None:
        files = Files.in_memory()
        runner = LoggingRunner(files)
        gate, _ = gate_over(files, runner)
        check_steps.plist_syntax(gate)
        self.assertEqual(runner.commands, [])

    def test_dependencies_need_installed_modules_or_a_dashboard_to_install_them_in(self) -> None:
        files = Files.in_memory()
        runner = LoggingRunner(files)
        gate, _ = gate_over(files, runner)
        self.assertFalse(check_steps.dependencies(gate))
        files.make_directories(f"{INFRA}/version-dashboard")
        self.assertTrue(check_steps.dependencies(gate))
        self.assertEqual(argv_of(runner), [["npm", "ci", "--silent"]])
        files.make_directories(f"{INFRA}/version-dashboard/node_modules")
        self.assertTrue(check_steps.dependencies(gate))
        self.assertEqual(len(runner.commands), 1)

    def test_a_missing_script_is_said_and_not_run(self) -> None:
        files = Files.in_memory()
        runner = LoggingRunner(files)
        gate, out = gate_over(files, runner)
        check_steps.run_script(gate, check_steps.Script("s", "test_x.sh", "echo", "said", "echo"))
        self.assertIn("  FAILED test/test_x.sh is missing\n", out.getvalue())
        self.assertEqual(runner.commands, [])
        files.write_text(f"{INFRA}/test/test_x.sh", "")
        check_steps.run_script(gate, check_steps.Script("s", "test_x.sh", "echo", "said", "echo"))
        self.assertEqual(argv_of(runner), [["bash", "test/test_x.sh"]])


if __name__ == "__main__":
    unittest.main()
