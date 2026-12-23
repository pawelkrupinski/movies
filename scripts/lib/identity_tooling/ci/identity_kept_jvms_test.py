#!/usr/bin/env python3
"""identity_kept_jvms.py's pid decisions: what a pid file's text may name, and that a dead or malformed one is no live JVM."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

LIB = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, LIB)
sys.path.insert(0, os.path.join(LIB, "processes"))
from identity_tooling.ci import identity_kept_jvms as jvms  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402


class PidTest(unittest.TestCase):
    def test_a_pid_is_ascii_digits_only(self) -> None:
        self.assertEqual(42, jvms.pid_number("42"))
        for text in ("", "-1", "4 2", "4x", "٤٢"):
            self.assertIsNone(jvms.pid_number(text), text)

    def test_this_process_is_alive_and_malformed_or_huge_pids_are_not(self) -> None:
        self.assertTrue(jvms.alive(str(os.getpid())))
        self.assertFalse(jvms.alive("not-a-pid"))
        self.assertFalse(jvms.alive("9" * 40))


class ListenStateTest(unittest.TestCase):
    def test_the_socket_up_is_listening_whatever_else_is_true(self) -> None:
        self.assertIs(jvms.Listen.LISTENING, jvms.listen_state(True, False, 999, 10))

    def test_a_gone_jvm_died_before_the_deadline_is_looked_at(self) -> None:
        self.assertIs(jvms.Listen.DIED, jvms.listen_state(False, False, 999, 10))

    def test_an_alive_silent_jvm_waits_until_the_deadline_then_times_out(self) -> None:
        self.assertIs(jvms.Listen.WAITING, jvms.listen_state(False, True, 9, 10))
        self.assertIs(jvms.Listen.TIMED_OUT, jvms.listen_state(False, True, 10, 10))


class KeptFilesTest(unittest.TestCase):
    """The pid, tree and socket files of a kept JVM, on an in-memory disk; no process answers `ps` as a kept JVM."""

    def setUp(self) -> None:
        self.files = Files.in_memory("/cache")
        self.said: List[str] = []
        self.kept = jvms.KeptJvmFiles(self.files, tool_process.RecordingRunner(), {}, self.said.append, "/cache/serve", "IdentitySlice")

    def lay(self, key: str, tree: str) -> None:
        for suffix, text in ((".pid", "4242\n"), (".sock", ""), (".tree", tree + "\n")):
            self.files.write_text(self.kept.path(key, suffix), text)

    def test_read_is_the_text_without_its_last_newline_and_empty_when_there_is_none(self) -> None:
        self.files.write_text("a.pid", "4242\n")
        self.assertEqual(("4242", ""), (jvms.read(self.files, "a.pid"), jvms.read(self.files, "none")))

    def test_remove_takes_every_path_named_and_none_is_no_matter(self) -> None:
        self.files.write_text("a", "")
        self.files.write_text("b", "")
        jvms.remove(self.files, "a", "gone", "b")
        self.assertEqual([], self.files.list("."))

    def test_a_socket_is_what_the_disk_says_is_one(self) -> None:
        self.files.write_text("s", "")
        self.assertFalse(jvms.is_socket(self.files, "s"))

    def test_an_older_code_of_the_same_tree_is_forgotten_and_the_current_one_kept(self) -> None:
        self.lay("old", "/tree")
        self.lay("new", "/tree")
        self.lay("other", "/elsewhere")
        self.kept.drop_older("new", "/tree")
        self.assertEqual(["new.pid", "new.sock", "new.tree", "other.pid", "other.sock", "other.tree"], self.files.list("/cache/serve"))

    def test_stopping_all_forgets_each_pid_file_and_the_named_files_beside_it(self) -> None:
        self.lay("a", "/tree")
        self.files.write_text(self.kept.path("a", ".keeper.log"), "log")
        self.kept.stop_all((".sock", ".tree"))
        self.assertEqual(["a.keeper.log"], self.files.list("/cache/serve"))


if __name__ == "__main__":
    unittest.main()
