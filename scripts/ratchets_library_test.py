#!/usr/bin/env python3
# script-test-reads: vendor/ratchets/* scripts/ci/* scripts/design-rules/*
"""THE VENDORED RATCHETS LIBRARY IS AS RECORDED (ratchets_library.py): every file of vendor/ratchets has the digest VENDORED.tsv
records, none is added, edited or missing, the recorded tag is a release tag, and no file the library now holds is back here."""
from __future__ import annotations

import os
import re
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import ratchets_library  # noqa: E402
from seams import tool_files  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

BODY = b"x = 1\n"


def vendored(extra: bool = False) -> tool_files.Files:
    """A scratch checkout holding one vendored file and the table recording it (and, with `extra`, a file the table does not)."""
    files = tool_files.Files.in_memory("/work")
    files.make_directories("/work/vendor/ratchets/python/ratchets")
    files.write_bytes("/work/vendor/ratchets/python/ratchets/a.py", BODY)
    digest = ratchets_library.digest_of(BODY)
    files.write_text("/work/vendor/ratchets/VENDORED.tsv", f"tag\tv1.2.3\ncommit\t{'a' * 40}\npython/ratchets/a.py\t{digest}\n")
    if extra:
        files.write_bytes("/work/vendor/ratchets/python/ratchets/b.py", BODY)
    return files


class VendoredLibraryTest(unittest.TestCase):
    def test_the_real_tree_is_as_recorded_and_holds_no_moved_copy(self) -> None:
        files = tool_files.Files(tool_files.LocalDisk(), ROOT)
        self.assertEqual([], ratchets_library.problems(files) + ratchets_library.moved_problems(files))
        self.assertGreater(len(ratchets_library.vendored_files(files)), 50)  # it read the tree, not an empty directory

    def test_an_untouched_vendored_tree_holds(self) -> None:
        self.assertEqual([], ratchets_library.problems(vendored()))

    def test_an_edited_file_is_named(self) -> None:
        files = vendored()
        files.write_bytes("/work/vendor/ratchets/python/ratchets/a.py", b"x = 2\n")
        self.assertEqual(1, len(ratchets_library.problems(files)))
        self.assertIn("edited here", ratchets_library.problems(files)[0])

    def test_an_added_file_is_named(self) -> None:
        self.assertIn("an added file", ratchets_library.problems(vendored(extra=True))[0])

    def test_a_missing_file_is_named(self) -> None:
        files = vendored()
        files.remove("/work/vendor/ratchets/python/ratchets/a.py")
        self.assertIn("missing", ratchets_library.problems(files)[0])

    def test_a_table_off_its_shape_cannot_be_read(self) -> None:
        files = vendored()
        files.write_text("/work/vendor/ratchets/VENDORED.tsv", "tag\tmain\n")
        with self.assertRaises(ratchets_library.Unreadable):
            ratchets_library.problems(files)

    def test_a_copy_of_what_the_library_holds_is_named(self) -> None:
        files = tool_files.Files.in_memory("/work")
        files.make_directories("/work/scripts/ci")
        files.write_text("/work/scripts/ci/nosync_measure.py", "")
        self.assertEqual(1, len(ratchets_library.moved_problems(files)))

    def test_the_synced_paths_name_nothing_a_release_dropped(self) -> None:
        """v0.9.0 deleted parity/ (each consumer owns its expected differences); `git archive` of a path a tag lacks exits 128."""
        self.assertNotIn("parity", ratchets_library.PATHS)
        self.assertEqual(len(set(ratchets_library.PATHS)), len(ratchets_library.PATHS))


class ReleaseLacking(RecordingRunner):
    """The library's git at a release holding every vendored path but `missing`."""

    def __init__(self, *missing: str) -> None:
        super().__init__()
        self.held = [path for path in ratchets_library.PATHS if path not in missing]

    def captured(self, command: Command) -> Captured:
        return Captured(0, "\n".join(self.held) if "ls-tree" in command.argv else "", "")


class VendorableTest(unittest.TestCase):
    """Library parity #83 (2026-12-30): a dispatch with v0.60.0, a release older than jvm/test-support."""

    def test_a_release_without_a_vendored_path_is_refused_by_name_and_nothing_is_replaced(self) -> None:
        for command in ("vendorable", "sync"):
            with self.subTest(command=command):
                files, runner = vendored(), ReleaseLacking("jvm/test-support")
                with self.assertRaisesRegex(ratchets_library.Unreadable, "v0.60.0 cannot be vendored here: it has no jvm/test-support,"):
                    ratchets_library.run([command, "v0.60.0"], files, runner, {"HOME": "/home"})
                self.assertEqual([], ratchets_library.problems(files))

    def test_a_release_with_every_vendored_path_is_vendorable(self) -> None:
        self.assertEqual(0, ratchets_library.run(["vendorable", "v0.68.0"], vendored(), ReleaseLacking(), {"HOME": "/home"}))


# What the library's web page reads as a ratchet table (ratchets web/src/measure.ts isCandidate, baselines.ts isRatchetTable):
# a `.tsv` outside vendor/ and fixtures/, under quality/, baselines/ or resources/ (or named for a baseline or an exception),
# whose first comment lines name a BASELINE, EXCEPTIONS or EXEMPTIONS table.
PAGE_DIRECTORY = re.compile(r"(^|/)(quality|baselines?|resources)/")
PAGE_NAME = re.compile(r"(baseline|exception|exemption)[^/]*\.tsv$")
PAGE_EXCLUDED = re.compile(r"(^|/)(vendor|fixtures|node_modules)/")
PAGE_TABLE_WORD = re.compile(r"BASELINE|EXCEPTIONS|EXEMPTIONS")


# The directories that hold movies' ratchet tables: the page's candidates elsewhere hold none (2026-12-23).
TABLE_DIRECTORIES = ("test/resources", "quality")


def page_tables(files: tool_files.Files) -> list[str]:
    root = files.path(".")
    found = [os.path.relpath(p, root) for directory in TABLE_DIRECTORIES for p in files.under(directory)]
    candidates = [p for p in found if p.endswith(".tsv") and not PAGE_EXCLUDED.search(p) and (PAGE_DIRECTORY.search(p) or PAGE_NAME.search(p))]
    return [p for p in candidates if any(PAGE_TABLE_WORD.search(line) for line in comment_lines(files, p)[:8])]


def comment_lines(files: tool_files.Files, path: str) -> list[str]:
    return [line for line in files.read_text(path).splitlines() if line.startswith("#")]


def declared_tables(files: tool_files.Files) -> set[str]:
    rows = (line.split("\t") for line in files.read_text("ratchets.tsv").splitlines())
    return {cells[1] for cells in rows if cells[0] == "table-language" and len(cells) > 2}


class TableLanguagesTest(unittest.TestCase):
    def test_every_table_the_web_page_reads_declares_its_language(self) -> None:
        files = tool_files.Files(tool_files.LocalDisk(), ROOT)
        tables = page_tables(files)
        self.assertGreater(len(tables), 20)  # it read the tree
        self.assertEqual([], sorted(set(tables) - declared_tables(files)), "add a `table-language` row to ratchets.tsv: the page shows its rows as unknown")

if __name__ == "__main__":
    unittest.main()
