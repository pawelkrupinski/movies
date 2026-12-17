#!/usr/bin/env python3
"""cli_options.options: named values and positional arguments apart. Run: python3 scripts/ci/cli_options_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cli_options  # noqa: E402


class OptionsTest(unittest.TestCase):
    def test_named_values_and_positionals_come_apart_in_order(self) -> None:
        self.assertEqual(({"cc": "pl", "seed": "7"}, ["a", "b"]), cli_options.options(["a", "--cc", "pl", "b", "--seed", "7"]))

    def test_a_last_name_without_a_value_is_empty(self) -> None:
        self.assertEqual(({"force": ""}, []), cli_options.options(["--force"]))

    def test_no_arguments_are_none(self) -> None:
        self.assertEqual(({}, []), cli_options.options([]))


if __name__ == "__main__":
    unittest.main()
