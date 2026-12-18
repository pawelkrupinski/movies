#!/usr/bin/env python3
"""ios_compile_check.build_outcome and started: how one build's log is judged, and a command that cannot start."""
from __future__ import annotations

import io
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ios_compile_check as check  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams.tool_files import Files  # noqa: E402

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

    def test_a_command_that_cannot_start_exits_127_and_says_why_in_its_output(self) -> None:
        sink = io.BytesIO()
        self.assertEqual(127, check.started(sink, ["/no/such/command"], None))
        self.assertTrue(sink.getvalue().startswith(b"/no/such/command: "))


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
        self.assertTrue(check.deployment_target(self.files, {}))

    def test_a_missing_file_reads_as_no_floor(self) -> None:
        self.assertEqual([], check.matches(self.files, "ios/Package.swift", r"(.*)", lambda m: m.group(1)))
        self.assertFalse(check.deployment_target(self.files, {}))


if __name__ == "__main__":
    unittest.main()
