#!/usr/bin/env python3
"""js_quality_tools.ready finds node and npm through the machine's PATH search, never by its own look at the disk."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List, Optional
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from code_tools import js_quality_tools  # noqa: E402
from processes import machine  # noqa: E402
import tool_process  # noqa: E402


class ToolsDir:
    """A Runner answering the tool's `--tools-dir` with a directory that has no installed tools."""

    def run(self, command: tool_process.Command) -> int:
        return 0

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, "/nowhere/tools\n", "")


class Ready(unittest.TestCase):
    def ready_with(self, present: List[str], env: Dict[str, str]) -> bool:
        searched: List[Optional[str]] = []

        def on_path(program: str, path: Optional[str]) -> Optional[str]:
            searched.append(path)
            return f"/bin/{program}" if program in present else None

        with mock.patch.object(machine, "on_path", on_path):
            answer = js_quality_tools.ready("tool", ToolsDir(), env)
        self.assertTrue(all(path == env.get("PATH") for path in searched))
        return answer

    def test_without_node_it_is_not_ready(self) -> None:
        self.assertFalse(self.ready_with(["npm"], {"PATH": "/p"}))

    def test_node_and_npm_make_it_ready_when_the_tools_are_not_installed(self) -> None:
        self.assertTrue(self.ready_with(["node", "npm"], {"PATH": "/p"}))

    def test_node_without_npm_or_installed_tools_is_not_ready(self) -> None:
        self.assertFalse(self.ready_with(["node"], {}))


class RunnableTest(unittest.TestCase):
    def test_the_tools_can_be_had_when_installed_or_npm_is_here(self) -> None:
        self.assertTrue(js_quality_tools.runnable(True, None))
        self.assertTrue(js_quality_tools.runnable(False, "/usr/bin/npm"))
        self.assertFalse(js_quality_tools.runnable(False, None))


if __name__ == "__main__":
    unittest.main()
