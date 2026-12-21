#!/usr/bin/env python3
"""The pure decisions of identity_what_if_cli_mirror.py: freshness's report, a fence file's line and fate, the drain."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_cli_mirror_values as v  # noqa: E402


class MirrorValuesTest(unittest.TestCase):
    def test_a_field_of_the_report_is_the_column_of_the_matching_lines(self) -> None:
        report = "GENERATION pl 7\nTAIL pl 55 1000\nTAIL de 9 1000\n"
        self.assertEqual("7", v.field_of(report, "GENERATION", "pl", 2))
        self.assertEqual("", v.field_of(report, "GENERATION", "de", 2))

    def test_the_pinned_generation_is_the_seed_with_the_tail_digest_or_the_reason_there_is_none(self) -> None:
        gen, problem = v.generation_of("GENERATION pl 7\nTAIL pl 55 1000\n", "pl")
        self.assertRegex(gen, r"^7-tail[0-9a-f]{12}$")
        self.assertEqual("", problem)
        self.assertEqual(("seeding", ""), v.generation_of("GENERATION pl seeding\n", "pl"))
        self.assertIn("no tail position", v.generation_of("GENERATION pl 7\n", "pl")[1])
        self.assertIn("no seed generation", v.generation_of("GENERATION de 7\n", "pl")[1])

    def test_freshness_lines_besides_generation_and_tail_are_shown_whole(self) -> None:
        self.assertEqual("mirror: lagging\nnote\n", v.unparsed_lines("mirror: lagging\n\nGENERATION pl 7\nTAIL pl 5 1\nnote\n"))

    def test_the_tail_state_is_the_position_and_the_seconds_behind_or_a_question_mark(self) -> None:
        self.assertEqual(("55", "90"), v.tail_state_of("TAIL pl 55 910000\n", "pl", 1000))
        self.assertEqual(("55", "?"), v.tail_state_of("TAIL pl 55\n", "pl", 1000))
        self.assertIsNone(v.tail_state_of("TAIL de 55 1\n", "pl", 1000))
        self.assertEqual("", v.behind_of_state(None))
        self.assertEqual(("", ""), v.tail_position_and_behind(None))

    def test_a_mirror_drains_only_past_the_limit_and_only_with_a_number(self) -> None:
        self.assertTrue(v.needs_drain("1201", 20))
        self.assertFalse(v.needs_drain("1200", 20))
        self.assertFalse(v.needs_drain("?", 20))
        self.assertFalse(v.needs_drain("", 20))

    def test_a_fence_line_is_the_expiry_and_the_kind(self) -> None:
        self.assertEqual(("99", "run"), v.parse_fence("99 run\n"))
        self.assertEqual(("99", ""), v.parse_fence("99\n"))
        self.assertEqual(("", ""), v.parse_fence(""))

    def test_an_expiry_that_is_no_number_never_expires_and_none_means_zero(self) -> None:
        self.assertTrue(v.is_expired("10", 10))
        self.assertFalse(v.is_expired("11", 10))
        self.assertFalse(v.is_expired("soon", 10))
        self.assertTrue(v.is_expired("", 10))

    def test_what_becomes_of_a_fence(self) -> None:
        fate = v.fence_fate
        self.assertIs(v.FenceFate.REMOVE, fate(True, "run", True, False))
        self.assertIs(v.FenceFate.REMOVE, fate(False, "run", False, False))
        self.assertIs(v.FenceFate.OTHER_RUN, fate(False, "run", True, False))
        self.assertIs(v.FenceFate.KEEP, fate(False, "run", True, True))
        self.assertIs(v.FenceFate.KEEP, fate(False, "linger", True, False))
        self.assertTrue(v.is_fence_name("what-if-12") and not v.is_fence_name("other"))

    def test_a_mirror_mid_seed_or_due_a_reseed_cannot_be_pinned_to(self) -> None:
        self.assertIn("a seed is in flight", v.not_ready("pl", "seeding"))
        self.assertIn("a re-seed is due", v.not_ready("pl", "reseed-due"))
        self.assertEqual("", v.not_ready("pl", "12-tail9"))

    def test_what_the_mirror_did_since_it_was_pinned(self) -> None:
        self.assertEqual("", v.generation_drift("pl", "12-tail9", "12-tail9", "after the base"))
        self.assertIn("tailed a write during the run (generation 12-tail9 before the base, 12-tail10 after the head)",
                      v.generation_drift("pl", "12-tail9", "12-tail10", "after the head"))
        self.assertIn("re-seeded during the run (generation 12-tail9 before the base, 13-tail1 after the base)",
                      v.generation_drift("pl", "12-tail9", "13-tail1", "after the base"))


if __name__ == "__main__":
    unittest.main()
