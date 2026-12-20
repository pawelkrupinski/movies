#!/usr/bin/env python3
"""scripts/js-quality-report's disk reads over an in-memory checkout: the --root directory check and a node run's status (the whole tool is black-box in js_quality_report_test.py). Run: python3 scripts/js_quality_report_files_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import js_quality_report  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from ratchets.js_tools import Toolchain  # noqa: E402


class JsQualityReportFilesTest(unittest.TestCase):
    def test_a_root_must_be_a_directory(self) -> None:
        files = Files.in_memory("/")
        files.write_text("/a/file.txt", "x")
        self.assertEqual("/a", js_quality_report.directory(files, "/a"))
        for bad in ("/none", "/a/file.txt"):
            with self.assertRaises(js_quality_report.Refused) as caught:
                js_quality_report.directory(files, bad)
            self.assertEqual((1, f"js-quality-report: no directory {bad}"), (caught.exception.status, caught.exception.line))

    def test_a_node_status_is_the_runs_own_and_its_stderr_is_left_through(self) -> None:
        class Failing(tool_process.RecordingRunner):
            def captured(self, command: tool_process.Command) -> tool_process.Captured:
                return tool_process.Captured(3, "", "")
        runner = Failing()
        o = js_quality_report.Options(Files.in_memory("/"), runner, Toolchain.here())
        self.assertEqual(3, js_quality_report.node_status(o, ["node", "x.js"], {}))
        self.assertTrue(runner.commands[0].stderr_through)


if __name__ == "__main__":
    unittest.main()
