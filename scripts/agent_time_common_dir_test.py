#!/usr/bin/env python3
"""scripts/agent_time.py's `common_dir_of`: the git common dir a failed rev-parse leaves empty."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import agent_time  # noqa: E402
from tool_process import Captured  # noqa: E402


class CommonDirTest(unittest.TestCase):
    def test_a_successful_rev_parse_gives_its_trimmed_output(self) -> None:
        self.assertEqual("/r/.git", agent_time.common_dir_of(Captured(0, "/r/.git\n", "")))

    def test_a_failed_one_gives_the_empty_string(self) -> None:
        self.assertEqual("", agent_time.common_dir_of(Captured(128, "ignored", "fatal")))


if __name__ == "__main__":
    unittest.main()
