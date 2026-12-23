#!/usr/bin/env python3
"""tool_files.py: ONE contract suite run against both disks -- the real one over a temporary directory and the
in-memory one -- so the in-memory `Files` a unit test hands a tool behaves as the real one does: text round-trips as
UTF-8, a missing file is told apart, a write makes its directories, a replacement is whole or nothing, a listing is
sorted and filtered, `under` walks every file, a removal of nothing is fine unless asked otherwise, paths are taken
against the base. Each disk's own boundary (the real one's atomic temporary, the in-memory one's clock) beside it."""
from __future__ import annotations

import errno
import os
import shutil
import socket
import sys
import tempfile
import unittest
from typing import List
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from seams import tool_files  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class Contract:
    """Holds the suite out of unittest's discovery: only its subclasses run."""

    class FilesContract(unittest.TestCase):
        """The behaviour both disks owe. A subclass gives `files()`: a fresh, empty Files with its base an existing
        directory."""

        def files(self) -> Files:
            raise NotImplementedError

        def age(self, path: str, stamp: float) -> None:
            raise NotImplementedError  # the file's modification time set to `stamp`

        def setUp(self) -> None:
            self.f = self.files()

        def test_new_directories_of_one_parent_are_empty_and_never_the_same(self) -> None:
            first, second = self.f.new_directory("trees", "t."), self.f.new_directory("trees", "t.")
            self.assertEqual(
                (2, [], [], True), (len({first, second}), self.f.list(first), self.f.list(second), self.f.is_dir(first)))

        def test_physical_names_a_directory_and_nothing_else(self) -> None:
            self.f.write_text("d/a.txt", "x")
            self.assertEqual(
                (os.path.realpath(self.f.path("d")), "", ""), (self.f.physical("d"), self.f.physical("d/a.txt"), self.f.physical("gone")))

        def test_physical_of_no_path_is_no_directory_not_the_base(self) -> None:
            # os.path.isdir("") is False: a pid whose cwd is unknown, or an empty .root record, names no checkout
            self.assertEqual("", self.f.physical(""))

        def test_a_replacement_names_the_mode_a_file_then_has(self) -> None:
            self.f.replace_text("run.sh", "#!/bin/sh\n", mode=0o750)
            self.assertEqual(0o750, self.f.mode("run.sh"))
            with self.assertRaises(FileNotFoundError):
                self.f.mode("gone")

        def test_a_made_link_holds_its_text_is_told_from_a_file_and_is_copied_as_a_link(self) -> None:
            self.f.write_text("real/x.txt", "x")
            self.f.symlink("real/x.txt", "out/link")
            self.f.symlink("gone", "dangling")
            self.assertEqual(
                ("real/x.txt", True, True, False, True),
                (self.f.read_link("out/link"), self.f.is_link("out/link"), self.f.lexists("dangling"),
                 self.f.lexists("none"), self.f.lexists("real/x.txt")))
            self.f.copy_entry("dangling", "copy")
            self.assertEqual(("gone", ["copy", "dangling", "out", "real"]), (self.f.read_link("copy"), self.f.list(".")))
            with self.assertRaises(FileExistsError):
                self.f.symlink("else", "dangling")
            with self.assertRaises(OSError):
                self.f.read_link("real/x.txt")
            self.f.remove("dangling")
            self.assertEqual((False, True), (self.f.lexists("dangling"), self.f.exists("real/x.txt")))

        def test_a_bottom_up_walk_lists_children_first_and_names_every_other_entry_beside_the_directories(self) -> None:
            self.f.write_text("a/b/c.txt", "c")
            self.f.write_text("a/d.txt", "d")
            self.f.make_directories("a/empty")
            self.f.symlink("d.txt", "a/link")
            walked = [(os.path.relpath(d, self.f.path(".")), subs, names) for d, subs, names in self.f.walk_bottom_up(".")]
            self.assertEqual([("a/b", [], ["c.txt"]), ("a/empty", [], []), ("a", ["b", "empty"], ["d.txt", "link"]), (".", ["a"], [])], walked)

        def test_a_file_a_directory_and_nothing_are_no_socket(self) -> None:
            self.f.write_text("a.txt", "x")
            self.f.make_directories("d")
            self.assertEqual([False, False, False], [self.f.is_socket(p) for p in ("a.txt", "d", "gone")])

        def test_touch_makes_a_files_mtime_now_and_a_missing_file_is_an_error(self) -> None:
            self.f.write_text("a.txt", "x")
            self.age("a.txt", 5.0)
            self.f.touch("a.txt")
            self.assertGreater(self.f.mtime("a.txt"), 5.0)
            with self.assertRaises(FileNotFoundError):
                self.f.touch("missing.txt")

        def test_text_round_trips_as_utf8_and_a_relative_path_is_against_the_base(self) -> None:
            self.f.write_text("a.txt", "Łódź\n")
            self.assertEqual("Łódź\n", self.f.read_text("a.txt"))
            self.assertEqual("Łódź\n", self.f.read_text(self.f.path("a.txt")))
            self.assertEqual("Łódź\n", self.f.read_text("sub/../a.txt"))
            self.f.write_bytes("b.txt", b"ok \xff")
            with self.assertRaises(UnicodeDecodeError):
                self.f.read_text("b.txt")
            self.assertEqual("ok \ufffd", self.f.read_text("b.txt", errors="replace"))

        def test_an_append_adds_to_the_end_and_makes_the_file_and_its_directories(self) -> None:
            self.f.append_text("log/a.jsonl", "one\n")
            self.f.append_text("log/a.jsonl", "two\n")
            self.assertEqual("one\ntwo\n", self.f.read_text("log/a.jsonl"))

        def test_a_script_is_copied_whole_with_its_directories_and_the_text_it_had(self) -> None:
            self.f.write_text("a.py", "#!/usr/bin/env python3\nprint(1)\n")
            self.f.write_text("b.txt", "plain\n")
            self.f.copy_script("a.py", "x/y/a.py")
            self.f.copy_script("b.txt", "x/b.txt")
            self.assertEqual("#!/usr/bin/env python3\nprint(1)\n", self.f.read_text("x/y/a.py"))
            self.assertEqual("plain\n", self.f.read_text("x/b.txt"))

        def test_a_missing_file_raises_or_gives_the_default(self) -> None:
            with self.assertRaises(FileNotFoundError):
                self.f.read_text("none.txt")
            self.assertEqual("fallback", self.f.read_text_or("none.txt", "fallback"))
            self.f.write_bytes("odd.txt", b"ok \xff")
            self.assertEqual("ok \ufffd", self.f.read_text_or("odd.txt", "", "replace"))
            with self.assertRaises(FileNotFoundError):
                self.f.mtime("none.txt")

        def test_a_write_makes_its_directories(self) -> None:
            self.f.write_text("a/b/c.txt", "x")
            self.f.replace_text("d/e.txt", "y")
            self.assertTrue(self.f.is_dir("a/b") and self.f.is_file("a/b/c.txt") and self.f.is_file("d/e.txt"))
            self.assertFalse(self.f.is_file("a/b") or self.f.is_dir("a/b/c.txt") or self.f.exists("nowhere"))

        def test_replaced_bytes_are_the_whole_file_in_a_directory_made_for_them(self) -> None:
            self.f.replace_bytes("cache/trace.gz", b"\x1f\x8b one")
            self.f.replace_bytes("cache/trace.gz", b"\x1f\x8b two")
            self.assertEqual(b"\x1f\x8b two", self.f.read_bytes("cache/trace.gz"))
            self.assertEqual(["trace.gz"], self.f.list("cache"))

        def test_a_replacement_is_whole_and_a_block_that_raises_leaves_the_old_file(self) -> None:
            self.f.replace_text("state.json", "old")
            self.f.replace_text("state.json", "new")
            self.assertEqual("new", self.f.read_text("state.json"))
            with self.assertRaises(RuntimeError), self.f.replacing("state.json") as out:
                out.write("half")
                raise RuntimeError("boom")
            self.assertEqual("new", self.f.read_text("state.json"))
            with self.f.replacing("state.json") as out:
                out.write("one ")
                out.write("two")
            self.assertEqual("one two", self.f.read_text("state.json"))
            self.assertEqual(["state.json"], self.f.list("."))  # no temporary left beside it

        def test_a_listing_is_sorted_and_filtered_and_a_missing_directory_raises(self) -> None:
            for name in ("b.tsv", "a.tsv", "c.txt"):
                self.f.write_text(f"d/{name}", "")
            self.f.write_text("d/sub/x.tsv", "")
            self.assertEqual(["a.tsv", "b.tsv", "c.txt", "sub"], self.f.list("d"))
            self.assertEqual(["a.tsv", "b.tsv"], self.f.list("d", suffix=".tsv"))
            with self.assertRaises(FileNotFoundError):
                self.f.list("none")

        def test_matching_is_a_globs_paths_below_a_directory_taken_literally(self) -> None:
            for name in ("m/target/scala-3/zinc/a", "m/target/scala-2/x", "m/.hid/scala-1/y", "n/target/other/z"):
                self.f.write_text("w[1]/" + name, "x")
            below = self.f.path("w[1]")
            self.assertEqual([below + "/m/target/scala-2", below + "/m/target/scala-3"], self.f.matching("w[1]", "*/target/scala-*"))
            self.assertEqual([below + "/m/target"], self.f.matching("w[1]", "m/target"))
            self.assertEqual([], self.f.matching("w[1]", "*/gone/*") + self.f.matching("absent", "*"))

        def test_under_walks_every_file_below_a_directory_sorted(self) -> None:
            for name in ("d/z.txt", "d/sub/deeper/y.txt", "d/sub/x.txt", "other/w.txt"):
                self.f.write_text(name, "")
            self.assertEqual([self.f.path(p) for p in ("d/sub/deeper/y.txt", "d/sub/x.txt", "d/z.txt")], self.f.under("d"))

        def test_remove_of_nothing_is_fine_unless_asked_otherwise(self) -> None:
            self.f.write_text("a.txt", "x")
            self.f.remove("a.txt")
            self.assertFalse(self.f.exists("a.txt"))
            self.f.remove("a.txt")
            with self.assertRaises(FileNotFoundError):
                self.f.remove("a.txt", missing_ok=False)

        def test_a_rename_moves_a_directory_whole_but_never_onto_a_filled_one(self) -> None:
            self.f.write_text("part/a/x.gz", "x")
            self.assertTrue(self.f.rename("part", "cache"))
            self.assertEqual(self.f.read_text("cache/a/x.gz"), "x")
            self.assertFalse(self.f.exists("part"))
            self.f.write_text("other/y", "y")
            self.assertFalse(self.f.rename("other", "cache"))
            self.assertEqual(self.f.read_text("other/y"), "y")

        def test_a_directory_is_claimed_by_one_call_alone_and_never_with_a_missing_parent(self) -> None:
            self.f.make_directories("kept")
            self.assertTrue(self.f.claim_directory("kept/side.lock"))
            self.assertFalse(self.f.claim_directory("kept/side.lock"))
            self.assertFalse(self.f.claim_directory("absent/side.lock"))
            self.f.write_text("kept/file", "x")
            self.assertFalse(self.f.claim_directory("kept/file"))

        def test_a_file_renamed_onto_a_file_replaces_it_but_never_lands_on_a_directory(self) -> None:
            self.f.write_text("new.tsv", "new")
            self.f.write_text("kept.tsv", "old")
            self.assertTrue(self.f.rename("new.tsv", "kept.tsv"))
            self.assertEqual("new", self.f.read_text("kept.tsv"))
            self.assertFalse(self.f.exists("new.tsv"))
            self.f.make_directories("empty")
            self.assertFalse(self.f.rename("kept.tsv", "empty"))
            self.assertEqual(("new", True), (self.f.read_text("kept.tsv"), self.f.is_dir("empty")))

        def test_bytes_and_size_are_the_files_own(self) -> None:
            self.f.write_text("a.txt", "Łódź")
            self.assertEqual("Łódź".encode(), self.f.read_bytes("a.txt"))
            self.assertEqual(len("Łódź".encode()), self.f.size("a.txt"))
            with self.assertRaises(FileNotFoundError):
                self.f.size("none.txt")

        def test_bytes_are_written_whole_with_their_directories_and_no_path_is_a_link_by_itself(self) -> None:
            self.f.write_bytes("a/b/x.gz", b"\x1f\x8b\x00\xff")
            self.f.write_bytes("a/b/x.gz", b"\x00\xfe")
            self.assertEqual(b"\x00\xfe", self.f.read_bytes("a/b/x.gz"))
            self.assertFalse(any(self.f.is_link(p) for p in ("a/b/x.gz", "a", "none")))

        def test_a_file_is_copied_whole_with_its_directories_and_the_source_stays(self) -> None:
            self.f.write_bytes("a/report.json", b"\x00{\xff}")
            self.f.copy_file("a/report.json", "kept/deep/report-x.json")
            self.assertEqual(b"\x00{\xff}", self.f.read_bytes("kept/deep/report-x.json"))
            self.assertEqual(b"\x00{\xff}", self.f.read_bytes("a/report.json"))
            with self.assertRaises(FileNotFoundError):
                self.f.copy_file("none.json", "kept/none.json")

        def test_a_temporary_file_is_new_holds_its_text_and_is_the_callers_to_remove(self) -> None:
            first, second = self.f.temporary_file("page-", ".html", "<p>é</p>"), self.f.temporary_file("page-", ".html")
            self.addCleanup(self.f.remove, first)
            self.addCleanup(self.f.remove, second)
            self.assertNotEqual(first, second)
            self.assertEqual(("<p>é</p>", ""), (self.f.read_text(first), self.f.read_text(second)))
            self.assertTrue(os.path.basename(first).startswith("page-") and first.endswith(".html"))

        def test_a_temporary_file_of_a_given_directory_is_new_there_and_none_is_made_in_a_missing_one(self) -> None:
            self.f.make_directories("parts")
            first, second = self.f.temporary_file("a.", ".part", parent="parts"), self.f.temporary_file("a.", ".part", parent="parts")
            self.assertNotEqual(first, second)
            self.assertEqual(2, len(self.f.list("parts", ".part")))
            self.assertEqual(("", True), (self.f.read_text(first), os.path.basename(first).startswith("a.")))
            with self.assertRaises(OSError):
                self.f.temporary_file("a.", ".part", parent="missing")

        def test_a_renamed_file_keeps_its_permission_bits_alone_and_inside_a_renamed_directory(self) -> None:
            self.f.replace_text("a/tool", "#!x", mode=0o755)
            self.f.rename("a", "b")
            self.assertEqual(0o755, self.f.mode("b/tool"))

        def test_a_made_scratch_directory_is_empty_and_removed_by_the_caller(self) -> None:
            path = self.f.make_scratch("work-")
            self.assertEqual(([], True), (self.f.list(path), self.f.is_dir(path)))
            self.f.remove_tree(path)
            self.assertFalse(self.f.is_dir(path))

        def test_a_scratch_directory_is_new_empty_and_gone_with_its_contents_after_the_block(self) -> None:
            with self.f.scratch("proof-") as one, self.f.scratch("proof-") as two:
                self.assertNotEqual(one, two)
                self.assertTrue(self.f.is_dir(one) and self.f.list(one) == [])
                self.f.write_text(f"{one}/deep/x.txt", "x")
            self.assertFalse(self.f.exists(one) or self.f.exists(two))

        def test_a_tree_is_copied_whole_with_its_empty_directories_and_the_source_stays(self) -> None:
            self.f.write_bytes("src/a.bin", b"\x00\xff")
            self.f.write_text("src/deep/b.txt", "b")
            self.f.make_directories("src/empty")
            self.f.copy_tree("src", "dst/copy")
            self.assertEqual(b"\x00\xff", self.f.read_bytes("dst/copy/a.bin"))
            self.assertEqual("b", self.f.read_text("dst/copy/deep/b.txt"))
            self.assertTrue(self.f.is_dir("dst/copy/empty"))
            self.assertEqual("b", self.f.read_text("src/deep/b.txt"))

        def test_a_copied_tree_keeps_each_files_modification_time_and_merges_into_what_is_there(self) -> None:
            self.f.write_text("src/old.txt", "old")
            self.age("src/old.txt", 1_000.0)
            self.f.write_text("dst/keep.txt", "kept")
            self.f.copy_tree("src", "dst")
            self.assertEqual(1_000.0, self.f.mtime("dst/old.txt"))
            self.assertEqual("kept", self.f.read_text("dst/keep.txt"))
            with self.assertRaises(FileNotFoundError):
                self.f.copy_tree("none", "dst/none")

        def test_a_tree_copy_leaves_out_what_ignore_names_in_each_source_directory(self) -> None:
            for name in ("src/.git/HEAD", "src/a/.git/keep", "src/a/b.txt", "src/c.txt"):
                self.f.write_text(name, name)
            seen: List[str] = []

            def ignore(directory: str, names: List[str]) -> List[str]:
                seen.append(os.path.relpath(directory, self.f.path("src")))
                return [".git"] if directory == self.f.path("src") else []

            self.f.copy_tree("src", "dst", ignore)
            self.assertEqual(["a/.git/keep", "a/b.txt", "c.txt"], [os.path.relpath(p, self.f.path("dst")) for p in self.f.under("dst")])
            self.assertEqual(["."], seen[:1])

        def test_an_entry_is_copied_with_its_time_beside_what_is_there_and_the_source_stays(self) -> None:
            self.f.write_text("a/x.txt", "new")
            self.f.write_text("b/x.txt", "old")
            self.f.make_directories("c")
            self.age("a/x.txt", 7.0)
            self.f.copy_entry("a/x.txt", "b/x.txt")
            self.f.copy_entry("a/x.txt", "c/y.txt")
            self.assertEqual(("new", "new", "new", 7.0), (self.f.read_text("b/x.txt"), self.f.read_text("c/y.txt"),
                                                         self.f.read_text("a/x.txt"), self.f.mtime("c/y.txt")))
            with self.assertRaises(FileNotFoundError):
                self.f.copy_entry("none.txt", "c/z.txt")

        def test_a_writer_makes_the_file_empty_with_its_directories_and_holds_what_is_written_once_closed(self) -> None:
            self.f.write_text("out/log.bin", "old")
            with self.f.writer("out/log.bin") as sink, self.f.writer("deep/er/new.bin") as other:
                sink.write(b"\x00a")
                other.write(b"b")
            self.assertEqual((b"\x00a", b"b"), (self.f.read_bytes("out/log.bin"), self.f.read_bytes("deep/er/new.bin")))

        def test_a_move_takes_a_file_or_a_directory_whole_and_the_source_is_gone(self) -> None:
            self.f.write_text("src/a.txt", "a")
            self.f.write_text("dir/deep/b.txt", "b")
            self.f.move("src/a.txt", "dst-a.txt")
            self.f.move("dir", "dst-dir")
            self.assertEqual(("a", "b"), (self.f.read_text("dst-a.txt"), self.f.read_text("dst-dir/deep/b.txt")))
            self.assertFalse(self.f.exists("src/a.txt") or self.f.exists("dir"))
            with self.assertRaises(OSError):
                self.f.move("none", "elsewhere")

        def test_lines_are_the_texts_lines_with_their_newlines_and_a_missing_file_fails_at_the_first(self) -> None:
            self.f.write_text("log.txt", "one\ntwo\nlast")
            self.assertEqual(["one\n", "two\n", "last"], list(self.f.lines("log.txt")))
            with self.assertRaises(FileNotFoundError):
                next(self.f.lines("none.txt"))

        def test_a_link_file_holds_the_sources_bytes_replaces_a_target_and_needs_a_source(self) -> None:
            self.f.write_bytes("a.bin", b"\x00big")
            self.f.write_bytes("b.bin", b"old")
            self.f.link_file("a.bin", "b.bin")
            self.f.link_file("a.bin", "c.bin")
            self.assertEqual([b"\x00big"] * 3, [self.f.read_bytes(n) for n in ("a.bin", "b.bin", "c.bin")])
            with self.assertRaises(FileNotFoundError):
                self.f.link_file("none.bin", "d.bin")

        def test_remove_tree_takes_a_directory_with_all_below_it_and_nothing_is_fine(self) -> None:
            self.f.write_text("tree/deep/x.txt", "x")
            self.f.write_text("treehouse/y.txt", "y")
            self.f.remove_tree("tree")
            self.f.remove_tree("tree")
            self.assertFalse(self.f.exists("tree"))
            self.assertTrue(self.f.is_file("treehouse/y.txt"))

        def test_mtime_is_a_written_files(self) -> None:
            self.f.write_text("a.txt", "x")
            self.assertIsInstance(self.f.mtime("a.txt"), float)


class LocalDiskContractTest(Contract.FilesContract):
    def files(self) -> Files:
        self.directory = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.directory)
        return Files(tool_files.LocalDisk(), self.directory)

    def age(self, path: str, stamp: float) -> None:
        os.utime(self.f.path(path), (stamp, stamp))

    def test_its_mtime_is_the_files_own(self) -> None:
        self.f.write_text("a.txt", "x")
        self.assertEqual(os.path.getmtime(os.path.join(self.directory, "a.txt")), self.f.mtime("a.txt"))

    def test_a_copied_script_is_executable_only_with_a_shebang(self) -> None:
        f = self.files()
        f.write_text("a.py", "#!/usr/bin/env python3\n")
        f.write_text("b.txt", "x\n")
        f.copy_script("a.py", "c/a.py")
        f.copy_script("b.txt", "c/b.txt")
        self.assertTrue(os.access(f.path("c/a.py"), os.X_OK))
        self.assertFalse(os.access(f.path("c/b.txt"), os.X_OK))

    def test_a_link_is_told_apart_and_under_never_follows_a_linked_directory(self) -> None:
        self.f.write_text("real/x.txt", "x")
        os.symlink(self.f.path("real/x.txt"), self.f.path("file-link"))
        os.symlink(self.f.path("real"), self.f.path("dir-link"))
        self.assertEqual([True, True, False], [self.f.is_link(p) for p in ("file-link", "dir-link", "real")])
        self.assertEqual([self.f.path("file-link"), self.f.path("real/x.txt")], self.f.under("."))

    def test_a_bottom_up_walk_never_follows_a_linked_directory(self) -> None:
        self.f.write_text("real/x.txt", "x")
        os.symlink(self.f.path("real"), self.f.path("dir-link"))
        walked = [(os.path.relpath(d, self.f.path(".")), subs, names) for d, subs, names in self.f.walk_bottom_up(".")]
        self.assertEqual([("real", [], ["x.txt"]), (".", ["real"], ["dir-link"])], walked)

    def test_a_unix_socket_file_is_a_socket(self) -> None:
        with tempfile.TemporaryDirectory(dir="/tmp") as short:  # a socket's path must fit 104 bytes
            address = os.path.join(short, "s")
            with socket.socket(socket.AF_UNIX) as listening:
                listening.bind(address)
                self.assertTrue(Files(tool_files.LocalDisk(), short).is_socket("s"))

    def test_a_copied_entry_that_is_a_link_stays_a_link(self) -> None:
        self.f.write_text("real/x.txt", "x")
        os.symlink(self.f.path("real/x.txt"), self.f.path("file-link"))
        self.f.copy_entry("file-link", "copy-link")
        self.assertEqual((True, self.f.path("real/x.txt")), (self.f.is_link("copy-link"), os.readlink(self.f.path("copy-link"))))

    def test_a_scratch_directory_is_named_by_its_real_path_even_under_a_linked_temporary_directory(self) -> None:
        os.symlink(self.directory, os.path.join(self.directory, "tmp-link"))
        self.addCleanup(setattr, tempfile, "tempdir", tempfile.tempdir)
        tempfile.tempdir = os.path.join(self.directory, "tmp-link")
        with self.f.scratch("real-") as scratch:
            self.assertEqual(os.path.realpath(scratch), scratch)
            self.assertNotIn("tmp-link", scratch)

    def test_a_link_file_is_a_hard_link_on_one_device_and_a_copy_when_the_link_is_refused(self) -> None:
        self.f.write_text("a.bin", "big")
        self.f.link_file("a.bin", "b.bin")
        self.assertEqual(os.stat(self.f.path("a.bin")).st_ino, os.stat(self.f.path("b.bin")).st_ino)
        crossing = OSError(errno.EXDEV, "cross-device")
        with mock.patch("os.link", side_effect=crossing):
            self.f.link_file("a.bin", "c.bin")
        self.assertNotEqual(os.stat(self.f.path("a.bin")).st_ino, os.stat(self.f.path("c.bin")).st_ino)
        self.assertEqual("big", self.f.read_text("c.bin"))
        with mock.patch("os.link", side_effect=OSError(errno.EPERM, "refused")):
            self.f.link_file("a.bin", "d.bin")
        self.assertEqual(("big", False), (self.f.read_text("d.bin"),
                                          os.stat(self.f.path("a.bin")).st_ino == os.stat(self.f.path("d.bin")).st_ino))

    def test_a_move_across_devices_copies_then_removes(self) -> None:
        self.f.write_text("src/a.txt", "a")
        with mock.patch("os.rename", side_effect=OSError(errno.EXDEV, "cross-device")):
            self.f.move("src/a.txt", "dst.txt")
        self.assertEqual(("a", False), (self.f.read_text("dst.txt"), self.f.exists("src/a.txt")))

    def test_a_replacement_keeps_its_mode(self) -> None:
        self.f.replace_text("run.sh", "#!/bin/sh\n", mode=0o755)
        self.assertEqual(0o755, os.stat(os.path.join(self.directory, "run.sh")).st_mode & 0o777)


class InMemoryDiskContractTest(Contract.FilesContract):
    def files(self) -> Files:
        self.clock = [100.0]
        return Files.in_memory("/work", now=lambda: self.clock[0])

    def age(self, path: str, stamp: float) -> None:
        assert isinstance(self.f.disk, tool_files.InMemoryDisk)
        self.f.disk.stamps[self.f.path(path)] = stamp

    def test_its_mtime_is_the_injected_clocks_at_the_write(self) -> None:
        self.f.write_text("a.txt", "x")
        self.clock[0] = 250.0
        self.assertEqual(100.0, self.f.mtime("a.txt"))
        self.f.replace_text("a.txt", "y")
        self.assertEqual(250.0, self.f.mtime("a.txt"))

    def test_a_link_is_told_apart_and_under_never_follows_a_linked_directory(self) -> None:
        self.f.write_text("real/x.txt", "x")
        self.f.write_text("file-link", "x")
        self.f.make_directories("dir-link")
        assert isinstance(self.f.disk, tool_files.InMemoryDisk)
        self.f.disk.links.update({self.f.path("file-link"), self.f.path("dir-link")})
        self.assertEqual([True, True, False], [self.f.is_link(p) for p in ("file-link", "dir-link", "real")])
        self.assertEqual([self.f.path("file-link"), self.f.path("real/x.txt")], self.f.under("."))
        self.f.remove("file-link")
        self.assertFalse(self.f.is_link("file-link"))

    def test_a_socket_is_the_path_a_test_marks_one(self) -> None:
        self.f.write_text("s", "")
        assert isinstance(self.f.disk, tool_files.InMemoryDisk)
        self.f.disk.sockets.add(self.f.path("s"))
        self.assertEqual([True, False], [self.f.is_socket("s"), self.f.is_socket("t")])

    def test_a_write_into_no_directory_or_over_one_fails_as_the_disk_would(self) -> None:
        disk = tool_files.InMemoryDisk()
        with self.assertRaises(FileNotFoundError):
            disk.write("/no/such/dir/a.txt", b"")
        disk.make_directories("/d")
        with self.assertRaises(IsADirectoryError):
            disk.write("/d", b"")


if __name__ == "__main__":
    unittest.main()
