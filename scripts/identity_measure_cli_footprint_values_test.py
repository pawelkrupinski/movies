#!/usr/bin/env python3
"""The pure decisions of identity_measure_cli_footprint.py: the trace asset, the base's code key, the check's answer."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_measure_cli_footprint_values as v  # noqa: E402

CHANNEL = v.Channel


class FootprintValuesTest(unittest.TestCase):
    def test_the_newest_listed_trace_of_the_code_over_the_pinned_pair_or_a_named_recording(self) -> None:
        names = "takes-trace-pl-abc-p9.gz 10\ntakes-trace-pl-abc-n7.gz 20\ntakes-trace-pl-abc-p3.gz 30\n"
        self.assertEqual(("takes-trace-pl-abc-p9.gz", "10"), v.find_trace_asset(names, "pl", "abc", ""))
        self.assertEqual(("takes-trace-pl-abc-n7.gz", "20"), v.find_trace_asset(names, "pl", "abc", "7"))
        self.assertIsNone(v.find_trace_asset(names, "de", "abc", ""))
        self.assertIsNone(v.find_trace_asset(names, "pl", "zzz", ""))

    def test_a_missing_trace_names_the_country_the_code_and_what_it_was_over(self) -> None:
        self.assertEqual("footprint: no trace of pl at the base's identity code (abc, 123456789) over the pinned pair -- "
                         "the full measure", v.missing_trace_message("pl", "abc", "1234567890", ""))
        self.assertIn("over recording 7", v.missing_trace_message("pl", "abc", "1234567890", "7"))

    def test_a_cached_trace_is_named_by_asset_and_size(self) -> None:
        self.assertEqual("takes-trace-pl-abc-p9.10.jsonl.gz", v.cached_trace_name("takes-trace-pl-abc-p9.gz", "10"))

    def test_the_code_key_is_none_without_a_listing_and_24_hex_digits_with_one(self) -> None:
        self.assertIsNone(v.tree_key(None))
        key = v.tree_key("")
        self.assertEqual(24, len(key or ""))
        self.assertNotEqual(key, v.tree_key("x"))

    def test_readings_alike_say_the_last_line_of_the_check_and_nothing_else(self) -> None:
        r = v.check_report("pl", 0, "[normalizer-trace] a\nnoise\n[normalizer-trace] 3 alike\n", "", "d.tsv")
        self.assertIs(v.Readings.ALIKE, r.readings)
        self.assertEqual((v.Emission(CHANNEL.SAY, "footprint: pl: 3 alike"),), r.emissions)

    def test_readings_otherwise_show_the_first_twenty_differing_lines(self) -> None:
        r = v.check_report("pl", 1, "", "".join(f"{i}\n" for i in range(30)), "d.tsv")
        self.assertIs(v.Readings.OTHERWISE, r.readings)
        self.assertEqual("footprint: pl: ", r.emissions[0].text)
        self.assertEqual(CHANNEL.STDERR, r.emissions[2].channel)
        self.assertEqual(20, r.emissions[2].text.count("\n"))

    def test_readings_that_cannot_be_made_again_still_read_otherwise_and_name_the_differ_file(self) -> None:
        r = v.check_report("pl", 3, "", "", "d.tsv")
        self.assertIs(v.Readings.OTHERWISE, r.readings)
        self.assertIn("d.tsv", r.emissions[1].text)

    def test_a_check_that_failed_is_unchecked_and_its_whole_log_goes_to_stderr(self) -> None:
        r = v.check_report("pl", 2, "boom\n", "", "d.tsv")
        self.assertIs(v.Readings.UNCHECKED, r.readings)
        self.assertEqual(v.Emission(CHANNEL.STDERR, "boom\n"), r.emissions[1])

    def test_a_proved_footprint_lays_out_a_directory_a_country_and_a_row_each(self) -> None:
        files = v.unmoved_files("base1", ["pl", "de"])
        self.assertEqual(["identity-takes-de/base.txt", "identity-takes-de/verdict.txt",
                          "identity-takes-pl/base.txt", "identity-takes-pl/verdict.txt"], sorted(files))
        self.assertEqual("base1\n", files["identity-takes-pl/base.txt"])
        self.assertEqual({"pl": "footprint", "de": "footprint"}, v.unmoved_rows(["pl", "de"]))


if __name__ == "__main__":
    unittest.main()
