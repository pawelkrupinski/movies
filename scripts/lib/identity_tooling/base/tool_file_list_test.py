"""tool_file_list: a list file's entries, read as text and through the in-memory Files."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
from identity_tooling.base import tool_file_list  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class ToolFileListTest(unittest.TestCase):
    def test_blank_lines_and_comments_are_left_out_and_entries_stripped(self) -> None:
        text = "# header\nscripts/a.py\n\n  scripts/b.py  \n   \n#scripts/c.py\n"
        self.assertEqual(["scripts/a.py", "scripts/b.py"], tool_file_list.listed(text))

    def test_an_empty_text_lists_nothing(self) -> None:
        self.assertEqual([], tool_file_list.listed(""))

    def test_read_listed_reads_the_file_through_the_seam(self) -> None:
        files = Files.in_memory("/repo")
        files.write_text("/repo/list.txt", "# c\nx\ny\n")
        self.assertEqual(["x", "y"], tool_file_list.read_listed(files, "/repo/list.txt"))


if __name__ == "__main__":
    unittest.main()
