#!/usr/bin/env python3
# script-test-reads: vendor/ratchets/* scripts/ci/* scripts/design-rules/*
"""THE VENDORED RATCHETS LIBRARY IS AS RECORDED (ratchets_library.py): every file of vendor/ratchets has the digest VENDORED.tsv
records, none is added, edited or missing, the recorded tag is a release tag, and no file the library now holds is back here."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import ratchets_library  # noqa: E402
from seams import tool_files  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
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


if __name__ == "__main__":
    unittest.main()
