#!/usr/bin/env python3
"""convergence_setup's pure readings of a pair line: what it names, and the environment a hermetic leg gets from it."""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.dirname(os.path.abspath(__file__)), os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "scripts", "lib")]
import convergence_setup  # noqa: E402


class PairLineTest(unittest.TestCase):
    def test_a_pair_names_its_corpus_recording_tree_and_fills_or_nothing(self) -> None:
        self.assertEqual(("42", "t", "enrichment-de-42.tar.zst", "a b"), convergence_setup.pair_parts("42 t enrichment-de-42.tar.zst a b"))
        self.assertEqual(("42", "t", "tree", ""), convergence_setup.pair_parts("42 t tree"))
        self.assertIsNone(convergence_setup.pair_parts("42 t"))

    def test_a_named_recording_adds_its_name_to_the_legs_environment(self) -> None:
        plain = convergence_setup.leg_exports("42", "tree", "f", False)
        self.assertEqual([("KINOWO_CONVERGENCE_PIN_CORPUS_RUN", "42"), ("KINOWO_CONVERGENCE_TREE_ASSET", "tree"),
                          ("KINOWO_CONVERGENCE_FILL_ASSETS", "f")], plain)
        self.assertEqual(("KINOWO_CONVERGENCE_NAMED_RECORDING", "42"), convergence_setup.leg_exports("42", "tree", "f", True)[-1])


if __name__ == "__main__":
    unittest.main()
