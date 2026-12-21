#!/usr/bin/env python3
"""pre_push_scripttests.py: a failed self-run shows the table's failing rows first, so agentctl's verdict names the test."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "..", "lib"))
from pre_push_hook.checks import pre_push_scripttests as st  # noqa: E402


class FailureLinesTest(unittest.TestCase):
    def test_a_failing_row_behind_a_long_block_is_still_shown_first(self) -> None:
        log = ["PASS      3s  scripts/a-test.sh", *[f"noise {i}" for i in range(200)], "FAIL      9s  scripts/b-test.sh",
               "POLLUTE  505s  scripts/c-test.sh (floor)"]
        shown = st.failure_lines(log)
        self.assertEqual(["FAIL      9s  scripts/b-test.sh", "POLLUTE  505s  scripts/c-test.sh (floor)"], shown[:2])
        self.assertEqual(st.SHOWN, len(shown))
        self.assertNotIn("PASS      3s  scripts/a-test.sh", shown)


class FloorBashTest(unittest.TestCase):
    def test_the_floor_run_is_asked_unless_the_runner_predates_it_or_floor_is_skipped(self) -> None:
        self.assertEqual(st.FloorRun.NOT_ASKED, st.floor_run_asked(False, True))
        self.assertEqual(st.FloorRun.SKIPPED, st.floor_run_asked(True, True))
        self.assertEqual(st.FloorRun.ASKED, st.floor_run_asked(True, False))

    def test_scripts_floor_bash_gives_its_path_or_the_reason_it_failed(self) -> None:
        self.assertEqual(("/opt/bash3", ""), st.floor_reported(0, "/opt/bash3\n", ""))
        self.assertEqual(("/bin/bash", ""), st.floor_reported(0, "\n", ""))
        self.assertEqual(("", "bash 3.2 (no brew bash 3)"), st.floor_reported(1, "", "no brew\nbash 3"))


class LinuxPassTest(unittest.TestCase):
    def test_linux_needs_no_docker_pass_and_a_skip_or_an_older_runner_has_none(self) -> None:
        self.assertEqual(st.LinuxPass.IS_NATIVE, st.linux_pass_kind("Linux", False, True))
        self.assertEqual(st.LinuxPass.NONE, st.linux_pass_kind("Darwin", True, True))
        self.assertEqual(st.LinuxPass.NONE, st.linux_pass_kind("Darwin", False, False))
        self.assertEqual(st.LinuxPass.DOCKER, st.linux_pass_kind("Darwin", False, True))

    def test_a_runner_from_before_floor_gets_its_floor_run_apart(self) -> None:
        self.assertTrue(st.apart_wanted("/b3", []))
        self.assertFalse(st.apart_wanted("/b3", ["--floor", "/b3"]))
        self.assertFalse(st.apart_wanted("", []))


if __name__ == "__main__":
    unittest.main()
