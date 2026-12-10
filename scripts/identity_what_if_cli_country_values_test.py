#!/usr/bin/env python3
"""The pure decisions of identity_what_if_cli_country.py and _verdict.py."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_cli_country_values as v  # noqa: E402


class CountryValuesTest(unittest.TestCase):
    def test_a_base_side_is_kept_by_its_transient_or_without_final_by_its_prod_takes(self) -> None:
        self.assertTrue(v.side_is_kept({"transient.tsv"}, True))
        self.assertTrue(v.side_is_kept({"prod.tsv"}, False))
        self.assertFalse(v.side_is_kept({"prod.tsv"}, True))
        self.assertFalse(v.side_is_kept([], False))

    def test_a_listing_in_both_diffs_counts_once_and_headers_not_at_all(self) -> None:
        model = ["country\tvenue\ttitle", "pl\tMuza\tAmator\told\tnew", "pl\tMuza\tObsession\told\tnew"]
        final = ["country\tvenue\ttitle", "pl\tMuza\tAmator\told\tnewer"]
        self.assertEqual(2, v.moved_in([model, final]))
        self.assertEqual(0, v.moved_in([]))

    def test_the_diff_asks_for_verify_and_json_only_when_wanted(self) -> None:
        plain = v.diff_args("pl", "/b", "/h", "/j", "/t", False, False)
        self.assertEqual(["diff", "--cc", "pl", "--base", "/b", "--head", "/h", "--judgements", "/j", "--tsv", "/t"], plain)
        self.assertEqual(plain + ["--verify", "--json"], v.diff_args("pl", "/b", "/h", "/j", "/t", True, True))

    def test_only_a_control_that_moved_takes_is_a_failure(self) -> None:
        self.assertIsNone(v.same_code_failure(False, 5, "pl", "HEAD", "a" * 40))
        self.assertIsNone(v.same_code_failure(True, 0, "pl", "HEAD", "a" * 40))
        message = v.same_code_failure(True, 3, "pl", "HEAD", "a" * 40)
        self.assertIsNotNone(message)
        self.assertIn("pl: the same code moved 3 take(s) (head HEAD = base aaaaaaaaaaaa)", message or "")


if __name__ == "__main__":
    unittest.main()
