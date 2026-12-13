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

    def test_directory_listing_sizes_walks_and_times(self) -> None:
        with ci_machine.scratch() as directory:
            ci_machine.make_directories(os.path.join(directory, "a", "b"))
            ci_machine.make_directories(os.path.join(directory, "a", "b"))
            ci_machine.write_text(os.path.join(directory, "a", "x.txt"), "abc")
            ci_machine.write_text(os.path.join(directory, "a", "b", "y.txt"), "")
            os.utime(os.path.join(directory, "a", "x.txt"), (5.0, 7.0))
            self.assertEqual(["a"], ci_machine.list_directory(directory))
            self.assertEqual(["b", "x.txt"], ci_machine.list_directory(os.path.join(directory, "a")))
            self.assertTrue(ci_machine.is_directory(os.path.join(directory, "a")))
            self.assertFalse(ci_machine.is_directory(os.path.join(directory, "a", "x.txt")))
            self.assertEqual(3, ci_machine.size(os.path.join(directory, "a", "x.txt")))
            self.assertEqual(7.0, ci_machine.mtime(os.path.join(directory, "a", "x.txt")))
            self.assertEqual({(os.path.join(directory, "a"), ("x.txt",)), (os.path.join(directory, "a", "b"), ("y.txt",))},
                             {(d, tuple(n)) for d, n in ci_machine.walk_files(os.path.join(directory, "a"))})
            self.assertEqual([], ci_machine.walk_files(os.path.join(directory, "none")))
            with self.assertRaises(FileNotFoundError):
                ci_machine.list_directory(os.path.join(directory, "none"))
            with self.assertRaises(FileNotFoundError):
                ci_machine.size(os.path.join(directory, "none"))

    def test_read_text_replaces_what_is_not_utf8_when_asked(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "b.bin")
            with open(path, "wb") as f:
                f.write(b"ok \xff")
            self.assertEqual(ci_machine.read_text(path, encoding="utf-8", errors="replace"), "ok �")
            with self.assertRaises(UnicodeDecodeError):
                ci_machine.read_text(path, encoding="utf-8")

    def test_glob_is_sorted_and_spans_directories_only_when_recursive(self) -> None:
        with ci_machine.scratch() as directory:
            for name in ("b/x.json", "a/y/x.json"):
                os.makedirs(os.path.dirname(os.path.join(directory, name)), exist_ok=True)
                ci_machine.write_text(os.path.join(directory, name), "{}", encoding="utf-8")
            pattern = os.path.join(directory, "**", "x.json")
            self.assertEqual([os.path.join(directory, "b", "x.json")], ci_machine.glob(pattern))
            self.assertEqual([os.path.join(directory, "a", "y", "x.json"), os.path.join(directory, "b", "x.json")],
                             ci_machine.glob(pattern, recursive=True))

    def test_scratch_is_removed_after_the_block(self) -> None:
        with ci_machine.scratch() as directory:
            self.assertTrue(os.path.isdir(directory))
        self.assertFalse(os.path.exists(directory))

    def test_which_finds_a_program_on_the_path(self) -> None:
        self.assertIsNotNone(ci_machine.which("sh"))
        self.assertIsNone(ci_machine.which("no-such-program-anywhere"))

    def test_lines_stream_a_file_with_their_newlines_and_the_encoding_asked(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "c.jsonl")
            ci_machine.write_text(path, '{"t": "é"}\n\n{"t": "b"}', encoding="utf-8")
            self.assertEqual(list(ci_machine.lines(path, encoding="utf-8")), ['{"t": "é"}\n', "\n", '{"t": "b"}'])

    def test_read_bytes_is_the_whole_file_unchanged(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "e.bin")
            with open(path, "wb") as f:
                f.write(b"#!/x\r\n\xff\x00")
            self.assertEqual(ci_machine.read_bytes(path), b"#!/x\r\n\xff\x00")
            with self.assertRaises(FileNotFoundError):
                ci_machine.read_bytes(os.path.join(directory, "absent"))

    def test_append_text_takes_an_encoding(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "d.txt")
            ci_machine.append_text(path, "é", encoding="utf-8")
            with open(path, "rb") as f:
                self.assertEqual(f.read(), "é".encode("utf-8"))

    def test_which_looks_on_the_path_it_is_given(self) -> None:
        with ci_machine.scratch() as directory:
            tool = os.path.join(directory, "tool-here")
            ci_machine.write_text(tool, "#!/bin/sh\n")
            self.assertIsNone(ci_machine.which("tool-here", path=directory))
            os.chmod(tool, 0o755)
            self.assertEqual(ci_machine.which("tool-here", path=directory), tool)
            self.assertTrue(ci_machine.is_executable(tool))
            self.assertFalse(ci_machine.is_executable(os.path.join(directory, "absent")))

    def test_run_gives_the_child_exactly_the_environment_named(self) -> None:
        done = ci_machine.run(["/usr/bin/env"], env={"ONLY": "this"}, stdout=ci_machine.PIPE)
        self.assertEqual(done.stdout, "ONLY=this\n")

    def test_run_folds_stderr_into_stdout_or_drops_it(self) -> None:
        argv = ["/bin/sh", "-c", "echo out; echo err >&2"]
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT).stdout, "out\nerr\n")
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, stderr=ci_machine.DEVNULL).stdout, "out\n")


if __name__ == "__main__":
    unittest.main()
