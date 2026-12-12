#!/usr/bin/env python3
"""identity_drift_ci_baseline.Poll.progress: each poll appends a timestamp line to $KINOWO_PROGRESS_FILE (the pre-push
hook's no-progress watchdog), through the injected Files; no file named, nothing written."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Mapping

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import identity_drift_ci_baseline as baseline  # noqa: E402
from seams.tool_files import Files  # noqa: E402


def poll(env: Mapping[str, str], files: Files) -> baseline.Poll:
    return baseline.Poll(None, "7", [], lambda: 0.0, 0.0, env, files)  # type: ignore[arg-type] # progress reads no run


class ProgressTest(unittest.TestCase):
    def test_a_line_is_appended_to_the_named_file(self) -> None:
        files = Files.in_memory()
        ticker = poll({"KINOWO_PROGRESS_FILE": "/p/progress"}, files)
        ticker.progress()
        ticker.progress()
        lines = files.read_text("/p/progress").splitlines()
        self.assertEqual(2, len(lines))
        self.assertTrue(all(line.isdigit() for line in lines))

    def test_no_file_named_writes_nothing(self) -> None:
        files = Files.in_memory()
        poll({}, files).progress()
        self.assertEqual([], files.list("/"))


if __name__ == "__main__":
    unittest.main()
