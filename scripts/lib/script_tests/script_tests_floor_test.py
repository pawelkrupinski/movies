"""The floor's constructs table read over its text (script_tests_floor): which rows count and how an ERE is read.
Run: python3 scripts/lib/script_tests/script_tests_floor_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.select.script_tests_floor import construct_rows  # noqa: E402


class ConstructRowsTest(unittest.TestCase):
    def test_a_comment_a_short_row_and_a_row_with_no_ere_are_no_construct(self) -> None:
        text = "# a comment\nonly-one-field\n\tno ere\nmapfile\tmapfile is bash 4\n"
        self.assertEqual(["mapfile is bash 4"], [c.why for c in construct_rows(text)])

    def test_the_one_posix_class_is_read_as_pythons_whitespace(self) -> None:
        [row] = construct_rows("declare[[:space:]]+-A\tdeclare -A is bash 4\n")
        self.assertTrue(row.pattern.search("declare\t -A m"))
        self.assertFalse(row.pattern.search("declare-A"))


if __name__ == "__main__":
    unittest.main()
