#!/usr/bin/env python3
"""The pure decisions of identity_measure_cli_results.py: the tooling hash's inputs, what is cached and stored, the notices."""
from __future__ import annotations

import hashlib
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_measure_cli_results_values as v  # noqa: E402


class ResultsValuesTest(unittest.TestCase):
    def test_the_tooling_files_are_the_closure_and_the_globbed_without_tests_sorted_each_once(self) -> None:
        globbed = ["/r/scripts/ci/b.py", "/r/scripts/ci/a.py", "/r/scripts/ci/a_test.py", "/r/scripts/ci/a_fixture.py"]
        self.assertEqual(["scripts/ci/a.py", "scripts/ci/b.py", "scripts/x", "scripts/y.py"],
                         v.tooling_files(["scripts/y.py", "scripts/x", "scripts/ci/b.py"], globbed, "/r"))

    def test_the_digest_is_the_first_sixteen_digits_of_the_sha256_of_the_listing(self) -> None:
        expected = hashlib.sha256(b"a 1\nb 2\n").hexdigest()[:16]
        self.assertEqual(expected, v.listing_digest([("a", "1"), ("b", "2")]))
        self.assertNotEqual(expected, v.listing_digest([("b", "2"), ("a", "1")]))

    def test_a_request_caches_unless_it_asks_for_no_cache_no_store_or_json(self) -> None:
        self.assertTrue(v.caching(False, False, False))
        for flags in ((True, False, False), (False, True, False), (False, False, True)):
            self.assertFalse(v.caching(*flags))

    def test_a_verdict_is_stored_only_for_a_caching_request_a_verdict_of_0_or_1_and_a_table_with_rows(self) -> None:
        self.assertTrue(v.stores(True, 1, "/t", 10))
        self.assertFalse(v.stores(False, 0, "/t", 10))
        self.assertFalse(v.stores(True, 2, "/t", 10))
        self.assertFalse(v.stores(True, 0, "", 0))
        self.assertFalse(v.stores(True, 0, "/t", 0))

    def test_the_store_message_says_whether_it_was_stored(self) -> None:
        self.assertEqual("cache: stored as n.json on release r", v.store_message(True, "n.json", "r"))
        self.assertEqual("cache: could not store n.json on release r (the next request measures again)",
                         v.store_message(False, "n.json", "r"))

    def test_the_cached_notice_names_the_run_the_pair_and_the_store_moment(self) -> None:
        self.assertEqual("CACHED verdict of run 77 (whole, pinned pl,de, stored 1970-01-01T00:01Z) -- --no-cache to measure again",
                         v.cached_notice("whole", "77", "", "pl,de", 60))
        self.assertIn("(whole, 123 pl,", v.cached_notice("whole", "77", "123", "pl,", 60))

    def test_a_stored_run_defaults_to_a_question_mark_and_moved_to_nothing(self) -> None:
        self.assertEqual("?", v.run_of({}))
        self.assertEqual("9", v.run_of({"run": 9}))
        self.assertEqual("\n", v.moved_line({}))
        self.assertEqual("pl de\n", v.moved_line({"moved": "pl de"}))

    def test_the_result_key_is_one_tab_separated_line(self) -> None:
        self.assertEqual("k\th\tb\n", v.result_key_line(["k", "h", "b"]))


if __name__ == "__main__":
    unittest.main()
