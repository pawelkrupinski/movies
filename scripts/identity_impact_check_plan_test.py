#!/usr/bin/env python3
"""identity_impact_check_modes.parse_plan: the hook's identity plan file into its summary and its sbt lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
for sub in ("lib", "ci", ""):
    sys.path.insert(0, os.path.join(HERE, sub))
import identity_impact_check_modes as modes  # noqa: E402
import identity_impact_check_tree as tree_module  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class HookRunner:
    """The pre-push hook: exits `code`, and writes `plan` to the plan file its environment names when there is one."""

    def __init__(self, files: Files, code: int, plan: str) -> None:
        self.files, self.code, self.plan = files, code, plan

    def run(self, command: tool_process.Command) -> int:
        if self.plan:
            self.files.write_text(command.env["PREPUSH_IDENTITY_PLAN"], self.plan)
        return self.code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(self.code, "", "")


class HookPlanTest(unittest.TestCase):
    def checkout(self, files: Files, code: int, plan: str) -> tree_module.Checkout:
        return tree_module.Checkout(HookRunner(files, code, plan), {}, "/repo", "/tree", files)

    def test_the_plan_the_hook_wrote_is_read(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/a.hook.plan", "# stale\n")
        self.assertEqual(("narrowed", ["x"]), modes.hook_plan(self.checkout(files, 0, "# narrowed\nx\n"), "/out/a"))

    def test_no_plan_file_is_no_area_and_a_stale_one_is_removed(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/a.hook.plan", "# stale\n")
        self.assertEqual((None, []), modes.hook_plan(self.checkout(files, 0, ""), "/out/a"))
        self.assertFalse(files.exists("/out/a.hook.plan"))

    def test_a_failed_hook_raises(self) -> None:
        with self.assertRaises(RuntimeError):
            modes.hook_plan(self.checkout(Files.in_memory(), 1, ""), "/out/a")


class ParsePlanTest(unittest.TestCase):
    def test_the_first_hash_line_is_the_summary_and_the_rest_are_sbt_lines(self) -> None:
        text = "# narrowed to uk\n# second comment\nworker/testOnly A\n\nworker/testOnly B\n"
        self.assertEqual(("narrowed to uk", ["worker/testOnly A", "worker/testOnly B"]), modes.parse_plan(text))

    def test_a_plan_with_no_summary_has_an_empty_one(self) -> None:
        self.assertEqual(("", ["worker/testOnly A"]), modes.parse_plan("worker/testOnly A\n"))


if __name__ == "__main__":
    unittest.main()
