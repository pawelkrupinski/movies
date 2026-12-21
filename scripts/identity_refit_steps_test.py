#!/usr/bin/env python3
"""The pure steps of scripts/identity_refit.py: the classpath commands, sbt's test summary and exported classpath, the CPU model."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_refit as r  # noqa: E402
from tool_process import Captured  # noqa: E402


class ClasspathStepsTest(unittest.TestCase):
    def test_a_shard_only_exports_the_classpath(self) -> None:
        self.assertEqual((["export worker/Test/fullClasspath"], "shard 1/4: the classpath"), r.classpath_steps("1/4"))

    def test_an_unsharded_run_tests_the_refit_first(self) -> None:
        commands, said = r.classpath_steps("")
        self.assertEqual(["worker/testOnly scripts.IdentityRefitSpec", "export worker/Test/fullClasspath"], commands)
        self.assertEqual("unit-testing the refit", said)


class SbtOutputTest(unittest.TestCase):
    def test_the_test_summary_keeps_the_lines_naming_tests(self) -> None:
        self.assertEqual("Tests: 3\nAll tests passed.\n", r.test_summary(["noise", "Tests: 3", "x", "All tests passed."]))
        self.assertEqual("", r.test_summary(["noise"]))

    def test_the_exported_classpath_is_the_last_classpath_line_without_colour_codes(self) -> None:
        lines = ["/a/b.jar:/c/classes", "\x1b[32m/d/e.jar:/f/resources\x1b[0m", "[info] done"]
        self.assertEqual("/d/e.jar:/f/resources", r.exported_classpath(lines))

    def test_no_classpath_line_gives_the_empty_string(self) -> None:
        self.assertEqual("", r.exported_classpath(["[info] nothing"]))


class CpuModelTest(unittest.TestCase):
    def test_lscpu_names_the_model(self) -> None:
        self.assertEqual("AMD EPYC", r.lscpu_model(Captured(0, "Arch: x\nModel name:   AMD EPYC \n", "")))

    def test_a_failed_or_nameless_lscpu_names_none(self) -> None:
        self.assertEqual("", r.lscpu_model(Captured(1, "Model name: x", "")))
        self.assertEqual("", r.lscpu_model(Captured(0, "Arch: x", "")))

    def test_the_sysctl_brand_is_its_first_line_or_empty(self) -> None:
        self.assertEqual("Apple M3", r.brand_string(Captured(0, "Apple M3\nmore", "")))
        self.assertEqual("", r.brand_string(Captured(1, "Apple M3", "")))
        self.assertEqual("", r.brand_string(Captured(0, "  \n", "")))


class RefitDecisionsTest(unittest.TestCase):
    def test_threads_default_to_every_processor_the_report_dir_to_the_working_directory(self) -> None:
        import identity_refit
        self.assertEqual(("4", "8", "1"), (identity_refit.thread_count("4", 8), identity_refit.thread_count("", 8),
                                           identity_refit.thread_count("", None)))
        self.assertEqual((".", "out"), (identity_refit.report_directory("r.md"), identity_refit.report_directory("out/r.md")))

    def test_kept_changes_are_checked_unless_unchanged_or_skipped(self) -> None:
        import identity_refit
        self.assertIn("nothing kept", identity_refit.nothing_to_check(True, False, "r") or "")
        self.assertIn("checks skipped", identity_refit.nothing_to_check(False, True, "r") or "")
        self.assertIsNone(identity_refit.nothing_to_check(False, False, "r"))

    def test_only_a_successful_unsharded_measure_goes_on_to_the_checks(self) -> None:
        import identity_refit
        self.assertEqual([True, False, False, False],
                         [identity_refit.concludes(0, ""), identity_refit.concludes(1, ""),
                          identity_refit.concludes(0, "1/4"), identity_refit.concludes(2, "1/4")])


if __name__ == "__main__":
    unittest.main()
