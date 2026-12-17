#!/usr/bin/env python3
"""mirror_upkeep over in-memory files and a canned process table: the log trimmed in place past its cap and left under
it, an unreadable runtime file making the code digest "" (never a change), and the sweep stopping each orphan once."""
from __future__ import annotations

import io
import os
import sys
import unittest
from contextlib import redirect_stdout
from typing import List
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mirror_upkeep  # noqa: E402
import ps_table  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class LogTrimTest(unittest.TestCase):
    def test_a_log_past_its_cap_keeps_its_last_lines(self) -> None:
        files = Files.in_memory()
        files.write_text("/log", "".join(f"line {n}\n" for n in range(50)))
        with mock.patch.object(mirror_upkeep, "MAX_LOG_BYTES", 10), mock.patch.object(mirror_upkeep, "LOG_KEEP_LINES", 3), \
                redirect_stdout(io.StringIO()):
            mirror_upkeep.trimmed(files, "/log")
        self.assertEqual("line 47\nline 48\nline 49\n", files.read_text("/log"))

    def test_a_log_under_its_cap_and_a_missing_one_are_left(self) -> None:
        files = Files.in_memory()
        files.write_text("/log", "a\nb\n")
        mirror_upkeep.trimmed(files, "/log")
        mirror_upkeep.trimmed(files, "/absent")
        self.assertEqual("a\nb\n", files.read_text("/log"))


class FingerprintTest(unittest.TestCase):
    def test_a_runtime_file_that_cannot_be_read_is_no_digest(self) -> None:
        self.assertEqual("", mirror_upkeep.fingerprint(Files.in_memory()))

    def test_the_digest_follows_the_bytes_of_every_runtime_file(self) -> None:
        files = Files.in_memory()
        for path in mirror_upkeep.runtime_files(Files.here()):
            files.write_bytes(path, b"x")
        first = mirror_upkeep.fingerprint(files)
        files.write_bytes(mirror_upkeep.here("mirror.sh"), b"y")
        self.assertEqual(40, len(first))
        self.assertNotEqual(first, mirror_upkeep.fingerprint(files))


class SweepTest(unittest.TestCase):
    def test_each_orphaned_mirror_and_its_children_are_stopped_but_never_this_process(self) -> None:
        table = {1: ps_table.Process(1, 0, "launchd"),
                 10: ps_table.Process(10, 1, "/x/scripts/local-mirror/mirror.sh --reseed"),
                 11: ps_table.Process(11, 10, "mongosh"),
                 20: ps_table.Process(20, 5, "/x/scripts/local-mirror/mirror.sh"),
                 30: ps_table.Process(30, 1, "/x/scripts/local-mirror/mirror.py")}
        stopped: List[int] = []
        with redirect_stdout(io.StringIO()):
            mirror_upkeep.swept(table, 30, stopped.append)
        self.assertEqual([10, 11], sorted(stopped))


if __name__ == "__main__":
    unittest.main()
