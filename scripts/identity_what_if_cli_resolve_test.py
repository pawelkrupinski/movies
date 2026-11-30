#!/usr/bin/env python3
"""scripts/identity_what_if_cli_resolve.py's reading of the untracked sources a `--head .` code stamp hashes."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from identity_what_if_cli_resolve import untracked_names  # noqa: E402


class UntrackedNamesTest(unittest.TestCase):
    def test_a_checkout_with_no_untracked_source_names_none(self) -> None:
        self.assertEqual([], untracked_names(""))

    def test_each_listed_line_is_a_name(self) -> None:
        self.assertEqual(["a/B.scala", "c.tsv"], untracked_names("a/B.scala\nc.tsv\n"))
        self.assertEqual(["a/B.scala"], untracked_names("a/B.scala"))


if __name__ == "__main__":
    unittest.main()
