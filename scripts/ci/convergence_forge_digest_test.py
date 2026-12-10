#!/usr/bin/env python3
"""convergence_forge.tree_digest: the key over a tree listing is a function of the listed files alone."""
from __future__ import annotations

import hashlib
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import convergence_forge as forge  # noqa: E402

LISTING = "100644 blob aaa\tscripts/a.py\n100644 blob bbb\tdocs/b.md\n100755 blob ccc\tscripts/c.py\n"


class TreeDigestTest(unittest.TestCase):
    def test_only_the_listed_files_enter_the_digest_in_listing_order(self) -> None:
        expected = hashlib.sha256(b"100644 blob aaa\tscripts/a.py\n100755 blob ccc\tscripts/c.py\n").hexdigest()
        self.assertEqual(expected, forge.tree_digest("HEAD", ["scripts/**"], LISTING))

    def test_a_file_outside_the_patterns_changing_moves_nothing(self) -> None:
        moved = LISTING.replace("bbb", "zzz")
        self.assertEqual(forge.tree_digest("HEAD", ["scripts/**"], LISTING), forge.tree_digest("HEAD", ["scripts/**"], moved))
        self.assertNotEqual(forge.tree_digest("HEAD", ["docs/**"], LISTING), forge.tree_digest("HEAD", ["docs/**"], moved))

    def test_a_negated_pattern_takes_a_path_out(self) -> None:
        only_a = hashlib.sha256(b"100644 blob aaa\tscripts/a.py\n").hexdigest()
        self.assertEqual(only_a, forge.tree_digest("HEAD", ["scripts/**", "!scripts/c.py"], LISTING))

    def test_no_pattern_is_unproven_naming_the_commit(self) -> None:
        with self.assertRaises(forge.Unproven) as raised:
            forge.tree_digest("abc123", [], LISTING)
        self.assertIn("abc123 lists no convergence paths", str(raised.exception))


if __name__ == "__main__":
    unittest.main()
