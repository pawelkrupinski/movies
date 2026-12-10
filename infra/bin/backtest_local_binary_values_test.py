#!/usr/bin/env python3
"""The pure decisions of infra/bin/backtest_local_binary.py (backtest_local_binary_values.py)."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import backtest_local_binary_values as v  # noqa: E402


class BinaryValuesTest(unittest.TestCase):
    def test_the_first_lookup_that_found_something_wins(self) -> None:
        self.assertEqual("/b/nix", v.first_present([None, "/b/nix", "/c/nix"]))
        self.assertIsNone(v.first_present([None, ""]))

    def test_the_flake_matches_only_on_its_version_and_says_so_when_it_has_another(self) -> None:
        self.assertEqual((True, ""), v.flake_verdict(0, "2.50.1\n", "2.50.1"))
        matches, said = v.flake_verdict(0, "2.51.0\n", "2.50.1")
        self.assertFalse(matches)
        self.assertEqual("prometheus: the flake's nixpkgs has 2.51.0, production ran 2.50.1: using the upstream release", said)
        self.assertEqual((False, ""), v.flake_verdict(1, "2.50.1", "2.50.1"))

    def test_the_built_binary_is_the_last_output_path_and_a_failed_build_has_none(self) -> None:
        self.assertEqual("/nix/store/b-prometheus/bin/prometheus", v.built_binary(0, "/nix/store/a\n/nix/store/b-prometheus\n"))
        self.assertEqual("", v.built_binary(1, "/nix/store/a\n"))

    def test_the_release_is_named_for_the_system_and_the_normalised_architecture(self) -> None:
        self.assertEqual("prometheus-2.50.1.darwin-arm64", v.release_name("Darwin", "arm64", "2.50.1"))
        self.assertEqual("prometheus-2.50.1.linux-amd64", v.release_name("linux", "x86_64", "2.50.1"))
        with self.assertRaises(KeyError):
            v.release_name("linux", "riscv", "2.50.1")

    def test_a_checksum_listing_maps_names_to_digests_and_the_archive_must_match(self) -> None:
        sums = v.checksums("aaa  one.tar.gz\n\nbbb  two.tar.gz\n")
        self.assertEqual({"one.tar.gz": "aaa", "two.tar.gz": "bbb"}, sums)
        self.assertTrue(v.checksum_matches("bbb", sums, "two.tar.gz"))
        self.assertFalse(v.checksum_matches("bbb", sums, "one.tar.gz"))
        self.assertFalse(v.checksum_matches("bbb", sums, "missing.tar.gz"))


if __name__ == "__main__":
    unittest.main()
