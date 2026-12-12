#!/usr/bin/env python3
"""ci_machine's file helpers, the sparse scripts/ci checkout's only file seam: against a real temporary directory
(the filesystem is the behaviour of an adapter)."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402


class Files(unittest.TestCase):
    def test_write_read_append_round_trip(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "a.txt")
            self.assertFalse(ci_machine.exists(path))
            self.assertFalse(ci_machine.is_file(path))
            ci_machine.write_text(path, "one\n", encoding="utf-8")
            ci_machine.append_text(path, "two\n")
            self.assertTrue(ci_machine.is_file(path))
            self.assertEqual(ci_machine.read_text(path, encoding="utf-8"), "one\ntwo\n")

    def test_read_text_replaces_what_is_not_utf8_when_asked(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "b.bin")
            with open(path, "wb") as f:
                f.write(b"ok \xff")
            self.assertEqual(ci_machine.read_text(path, encoding="utf-8", errors="replace"), "ok �")
            with self.assertRaises(UnicodeDecodeError):
                ci_machine.read_text(path, encoding="utf-8")

    def test_scratch_is_removed_after_the_block(self) -> None:
        with ci_machine.scratch() as directory:
            self.assertTrue(os.path.isdir(directory))
        self.assertFalse(os.path.exists(directory))

    def test_which_finds_a_program_on_the_path(self) -> None:
        self.assertIsNotNone(ci_machine.which("sh"))
        self.assertIsNone(ci_machine.which("no-such-program-anywhere"))


if __name__ == "__main__":
    unittest.main()
