#!/usr/bin/env python3
"""scripts/label-lookup's pure reading of the local mirror's answers: freshness's line and mongosh's takes, loaded as a module."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
_loader = importlib.machinery.SourceFileLoader("label_lookup", os.path.join(HERE, "label-lookup"))
_spec = importlib.util.spec_from_loader(_loader.name, _loader)
assert _spec is not None
label_lookup = importlib.util.module_from_spec(_spec)
_loader.exec_module(label_lookup)


class MirrorTakesTest(unittest.TestCase):
    def test_freshness_is_its_first_line_without_the_verdict_word_else_stderr(self) -> None:
        self.assertEqual("seeded 3m ago", label_lookup.freshness_line("OK seeded 3m ago\nmore\n", "x"))
        self.assertEqual("boom", label_lookup.freshness_line("", " boom\n"))

    def test_the_takes_are_the_last_line_with_a_film_id_or_none(self) -> None:
        out = 'log\n[["Kino", "Dune  2", 123, "b"], ["Kino", "X", null, "c"]]\n'
        fresh, takes = label_lookup.mirror_takes("seeded", False, out, "db")
        self.assertEqual("seeded", fresh)
        self.assertEqual([("Kino", "Dune 2", "tmdb:123", "b"), ("Kino", "X", "none", "c")], takes)

    def test_a_stale_mirror_says_its_takes_are_as_of_then(self) -> None:
        fresh, _ = label_lookup.mirror_takes("seeded", True, "[]", "db")
        self.assertEqual("seeded -- NOT FRESH: its takes are as of then", fresh)

    def test_no_answer_is_no_mirror_and_no_takes(self) -> None:
        why, takes = label_lookup.mirror_takes("seeded", True, "not json", "mongodb://x/db")
        self.assertEqual(([], True), (takes, why.startswith("no mirror: the local prod mirror at mongodb://x/db did not")))


if __name__ == "__main__":
    unittest.main()
