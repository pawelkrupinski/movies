#!/usr/bin/env python3
"""data_records.py: a data file splits on newline alone, never on the other line breaks str.splitlines() knows."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from data_records import records  # noqa: E402


class RecordsTest(unittest.TestCase):
    def test_a_data_file_splits_on_newline_alone(self):
        self.assertEqual(["a\u2029b\u2028c\x85d\re", "f"], records("a\u2029b\u2028c\x85d\re\nf\n"))

    def test_a_final_newline_opens_no_line_and_an_empty_text_has_none(self):
        self.assertEqual(["a", "", "b"], records("a\n\nb"))
        self.assertEqual([""], records("\n"))
        self.assertEqual([], records(""))


if __name__ == "__main__":
    unittest.main()
