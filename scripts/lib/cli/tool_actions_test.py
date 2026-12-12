#!/usr/bin/env python3
"""tool_actions.py: annotations and groups as workflow-command lines on stdout; an output and a summary appended to
$GITHUB_OUTPUT / $GITHUB_STEP_SUMMARY, and nowhere when those are unset or empty."""
from __future__ import annotations

import io
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from cli import tool_actions  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class ActionsTest(unittest.TestCase):
    def test_workflow_commands(self) -> None:
        out = io.StringIO()
        actions = tool_actions.Actions({}, out, Files.in_memory())
        actions.annotate("error", "Order verdict (swift)", "REGRESSION")
        actions.group("control pass")
        actions.end_group()
        self.assertEqual("::error title=Order verdict (swift)::REGRESSION\n::group::control pass\n::endgroup::\n",
                         out.getvalue())

    def test_outputs_and_summaries_append_and_go_nowhere_off_actions(self) -> None:
        files = Files.in_memory()
        actions = tool_actions.Actions({"GITHUB_OUTPUT": "/o/output", "GITHUB_STEP_SUMMARY": "/o/summary"}, io.StringIO(), files)
        actions.output("verdict", "pass")
        actions.output("seed", "42")
        actions.summary("### one\n")
        tool_actions.Actions({"GITHUB_ENV": "/o/env"}, io.StringIO(), files).export("RUN", "42")
        self.assertEqual("RUN=42\n", files.read_text("/o/env"))
        self.assertEqual("verdict=pass\nseed=42\n", files.read_text("/o/output"))
        self.assertEqual("### one\n", files.read_text("/o/summary"))
        tool_actions.Actions({"GITHUB_OUTPUT": ""}, io.StringIO(), files).output("x", "y")
        self.assertEqual(["env", "output", "summary"], files.list("/o"))


if __name__ == "__main__":
    unittest.main()
