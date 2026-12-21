#!/usr/bin/env python3
"""The pure decisions of identity_slice_cli_modes.py: a trace's summary, the recording an inputs file names, the tag's commit."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_modes_values as v  # noqa: E402


class ModesValuesTest(unittest.TestCase):
    def test_a_summary_keeps_headings_agreements_and_takes_only(self) -> None:
        lines = ["== cluster\n", "noise\n", "agreement settled\n", "TAKE film 1\n", "take lower\n"]
        self.assertEqual(["== cluster", "agreement settled", "TAKE film 1"], v.summary_lines(lines))

    def test_the_recording_is_the_second_field_of_the_recording_rows(self) -> None:
        rows = ["recording\t573\n", "other\tx\n", "recording\n", "recording\t574\n"]
        self.assertEqual("573\n574", v.recording_of_inputs(rows))
        self.assertEqual("", v.recording_of_inputs([]))

    def test_the_tag_commit_is_the_first_field_of_each_line(self) -> None:
        self.assertEqual("abc\ndef", v.tag_commits("abc\trefs/tags/a\ndef\trefs/tags/b\n"))
        self.assertEqual("", v.tag_commits(""))

    def test_the_freshness_arguments_add_not_before_only_for_a_known_recording_moment(self) -> None:
        known = v.freshness_arguments("pl", "6", "2026-12-01T10:00")
        self.assertEqual(["pl", "--quiet", "--max-lag-hours", "6", "--need", v.NEED, "--not-before", "2026-12-01T10:00"], known)
        self.assertEqual(["pl", "--quiet", "--max-lag-hours", "6", "--need", v.NEED], v.freshness_arguments("pl", "6", ""))

    def test_a_stale_mirror_warns_an_absent_one_refuses_a_fresh_one_says_nothing(self) -> None:
        self.assertEqual((True, False), (v.mirror_notice(3).message.startswith("WARNING"), v.mirror_notice(3).refuse))
        self.assertEqual((True, True), (v.mirror_notice(2).message.startswith("no local prod mirror"), v.mirror_notice(2).refuse))
        self.assertEqual(v.MirrorNotice("", False), v.mirror_notice(0))

    def test_the_mirror_heading_names_the_recording_moment_or_says_it_is_unknown(self) -> None:
        self.assertIn("recording made 2026-12-01T10:00)", v.mirror_heading("2026-12-01T10:00"))
        self.assertIn("recording made at an unknown time)", v.mirror_heading(""))

    def test_the_capture_inputs_sit_beside_the_capture_whatever_its_name_ends_in(self) -> None:
        self.assertEqual("/c/pl.inputs", v.capture_inputs("/c/pl.json.gz"))
        self.assertEqual("/c/pl.txt.inputs", v.capture_inputs("/c/pl.txt"))

    def test_the_first_ref_is_this_checkout_when_none_is_asked(self) -> None:
        self.assertEqual("abc", v.first_ref(["abc", "def"]))
        self.assertEqual(".", v.first_ref([]))


if __name__ == "__main__":
    unittest.main()
