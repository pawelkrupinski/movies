#!/usr/bin/env python3
"""ios_compile_check.build_outcome and built: how one build's log is judged, and what a build runs through."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ios_compile_check as check  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

RACE = "/w/Foo.swift:12:5: warning: capture of 'self' with non-Sendable type 'Foo' in a '@Sendable' closure"


class BuildOutcomeTest(unittest.TestCase):
    def test_a_clean_log_passes_and_shows_nothing(self) -> None:
        self.assertEqual(check.Outcome("", [], True), check.build_outcome(0, "Compiling\n", "error:", "/t/log"))

    def test_a_failed_build_shows_only_its_matching_lines_and_names_its_log(self) -> None:
        outcome = check.build_outcome(65, "noise\nFoo.swift:1: error: no such thing\n", "error:", "/t/log")
        self.assertEqual(check.Outcome("Foo.swift:1: error: no such thing\n", ["full log: /t/log"], False), outcome)

    def test_a_concurrency_diagnostic_fails_a_build_that_compiled(self) -> None:
        outcome = check.build_outcome(0, f"{RACE}\n{RACE}\n", "error:", "/t/log")
        self.assertEqual(f"{RACE}\n", outcome.shown)
        self.assertFalse(outcome.passed)
        self.assertTrue(outcome.warnings[0].startswith("1 concurrency diagnostic(s)"))



class ScriptedRunner(RecordingRunner):
    """Runs every command to `code`, answering each probe with `probe`."""

    def __init__(self, code: int = 0, probe: int = 0) -> None:
        super().__init__()
        self.code, self.probe = code, probe

    def ran(self, command: Command) -> int:
        return self.code

    def captured(self, command: Command) -> Captured:
        return Captured(self.probe, "", "")


def checkout(runner: ScriptedRunner, files: Files) -> check.Checkout:
    return check.Checkout(files, runner, {"TMPDIR": "/tmp"}, "/repo")


class BuiltTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.files.make_directories("/tmp")

    def test_a_build_runs_in_the_checkouts_top_its_output_into_a_log_that_passing_removes(self) -> None:
        runner = ScriptedRunner()
        self.assertTrue(check.built(checkout(runner, self.files), "spm", "ok", "error:", ["swift", "build"], stdin=b"in"))
        command = runner.commands[0]
        self.assertEqual((["swift", "build"], "/repo", b"in"), (list(command.argv), command.cwd, command.input))
        self.assertFalse(self.files.exists(command.log or ""))

    def test_a_failed_build_keeps_its_log(self) -> None:
        runner = ScriptedRunner(code=65)
        self.assertFalse(check.built(checkout(runner, self.files), "spm", "ok", "error:", ["swift", "build"]))
        self.assertTrue(self.files.exists(runner.commands[0].log or ""))

    def test_a_toolchain_that_does_not_answer_its_probe_is_missing(self) -> None:
        self.assertFalse(checkout(ScriptedRunner(probe=127), self.files).answers(["swift", "--version"]))
        self.assertTrue(checkout(ScriptedRunner(), self.files).answers(["swift", "--version"]))


class TargetVerdictTest(unittest.TestCase):
    def test_one_floor_in_every_configuration_and_the_manifest_agrees(self) -> None:
        self.assertEqual((True, "iOS deployment target 17.0 in the project and the package"),
                         check.target_verdict(["17.0", "17.0"], ["17.0"]))

    def test_two_floors_in_the_project_disagree_with_the_manifest_and_both_are_named(self) -> None:
        agree, message = check.target_verdict(["17.0", "18.0"], ["17.0"])
        self.assertFalse(agree)
        self.assertIn("project.pbxproj says 17.0 18.0 , Package.swift 17.0 —", message)

    def test_a_missing_manifest_floor_says_nothing_rather_than_agreeing_with_nothing(self) -> None:
        self.assertEqual((False, "iOS deployment targets disagree: project.pbxproj says nothing, Package.swift nothing"
                                 " — raise both together"), check.target_verdict([], []))


class DeploymentTargetFilesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.files.write_text("ios/Kinowo.xcodeproj/project.pbxproj", "x IPHONEOS_DEPLOYMENT_TARGET = 17.0;\n")

    def test_the_floors_are_read_from_the_files_it_holds(self) -> None:
        self.files.write_text("ios/Package.swift", "platforms: [.iOS(.v17)]\n")
        self.assertTrue(check.deployment_target(check.Checkout(self.files, RecordingRunner(), {}, "")))

    def test_a_missing_file_reads_as_no_floor(self) -> None:
        self.assertEqual([], check.matches(self.files, "ios/Package.swift", r"(.*)", lambda m: m.group(1)))
        self.assertFalse(check.deployment_target(check.Checkout(self.files, RecordingRunner(), {}, "")))


if __name__ == "__main__":
    unittest.main()
