#!/usr/bin/env python3
"""convergence_publish's asset decisions over the release's asset names: what a prune and `dead` delete (the black-box
runs over a fake release are convergence_publish_test.py's).

    python3 .github/scripts/convergence_publish_assets_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in (".", "../../scripts/lib")]
import convergence_publish as publish  # noqa: E402


class PruneTest(unittest.TestCase):
    def test_a_stale_pair_goes_unless_its_run_is_protected_and_its_fills_go_with_it(self) -> None:
        names = ["enrichment-uk-100.tar.zst", "enrichment-uk-200.tar.zst", "enrichment-uk-300.tar.gz",
                 "fill-uk-100-9-1-convergence.tar.zst", "refetch-uk-200-9-1.tsv", "refused-uk-300-9-1.tsv",
                 "fill-uk-999-1-1.tsv", "fill-pl-555-1-1.tsv"]
        got = publish.pair_assets_to_prune("uk", ["enrichment-uk-100.tar.zst", "enrichment-uk-200.tar.zst"], ["200"], names)
        self.assertEqual(["enrichment-uk-100.tar.zst", "fill-uk-100-9-1-convergence.tar.zst", "fill-uk-999-1-1.tsv"], got)

    def test_nothing_listed_and_nothing_stale_prunes_nothing(self) -> None:
        self.assertEqual([], publish.pair_assets_to_prune("uk", [], [], None))


class PinnedTreeNameTest(unittest.TestCase):
    def test_a_complete_leg_over_a_known_corpus_run_names_its_pinned_copy(self) -> None:
        self.assertEqual("enrichment-uk-573.tar.zst", publish.pinned_tree_name("uk", "true", "573"))

    def test_an_incomplete_leg_or_an_unknown_run_pins_nothing(self) -> None:
        self.assertEqual([None, None], [publish.pinned_tree_name("uk", "false", "573"), publish.pinned_tree_name("uk", "true", "")])


class GzipTreeToRetireTest(unittest.TestCase):
    def test_the_gzip_tree_goes_only_when_the_release_holds_it(self) -> None:
        self.assertEqual([["enrichment-uk.tar.gz"], [], []],
                         [publish.gzip_tree_to_retire("uk", ["enrichment-uk.tar.gz", "enrichment-uk.tar.zst"]),
                          publish.gzip_tree_to_retire("uk", ["enrichment-uk.tar.zst"]), publish.gzip_tree_to_retire("uk", None)])


class DeadTest(unittest.TestCase):
    NAMES = ["enrichment-uk-573.tar.zst", "identity-overlay-uk-573.tar.gz", "identity-overlay-uk-36691290304.tar.gz",
             "identity-overlay-us-36691290304.tar.gz", "takes-uk-uk-1.tsv", "takes-us-us-1.tsv"]

    def test_overlays_of_a_run_with_no_tree_and_the_takes_go(self) -> None:
        self.assertEqual(["identity-overlay-uk-36691290304.tar.gz", "takes-uk-uk-1.tsv"],
                         publish.dead_assets("uk", self.NAMES, False))

    def test_the_takes_release_keeps_its_takes(self) -> None:
        self.assertEqual(["identity-overlay-uk-36691290304.tar.gz"], publish.dead_assets("uk", self.NAMES, True))


if __name__ == "__main__":
    unittest.main()
