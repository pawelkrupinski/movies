#!/usr/bin/env python3
"""identity_what_if_transient.py: a listing the head newly serves more than one value on the way fails the country, one
unsteady at the base already is reported, not failed; more waiting (served none) is flagged past its tolerance, never
failed; a selection's head is judged over its re-resolved listings alone; and the published rows carry every measure."""

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_transient as t  # noqa: E402


class TransientTest(unittest.TestCase):
    def test_a_new_unsteady_listing_fails_and_an_old_one_is_reported(self) -> None:
        base = t.Side({"old": "none -> tmdb:2 -> tmdb:3"}, [5, 2, 0])
        head = t.Side({"old": "none -> tmdb:2 -> tmdb:3", "fresh": "none -> tmdb:7 -> tmdb:8"}, [5, 2, 0])
        judged = t.judge("pl", base, head, None)
        self.assertTrue(judged.failed)
        self.assertEqual({"fresh": "none -> tmdb:7 -> tmdb:8"}, judged.new)
        self.assertIn("TRANSIENT FAILED pl: 1 listing(s)", "\n".join(t.render(judged)))
        self.assertFalse(t.judge("pl", base, base, None).failed)

    def test_served_none_growth_is_flagged_past_its_tolerance_never_failed(self) -> None:
        base = t.Side({}, [100, 40, 0])
        within = t.judge("us", base, t.Side({}, [115, 40, 0]), None)
        self.assertEqual([], within.flags)
        past = t.judge("us", base, t.Side({}, [116, 60, 10, 0]), None)
        self.assertFalse(past.failed)
        self.assertEqual(["served-none peak 116 > base 100 + 5% + 10", "served-none area 186 > base 140 + 5% + 10"], past.flags)
        self.assertEqual(3, base.settles_at)
        self.assertEqual(4, past.head.settles_at)

    def test_a_selection_is_judged_over_its_re_resolved_listings_and_its_series_not_compared(self) -> None:
        base = t.Side({"outside": "none -> tmdb:1 -> tmdb:2", "inside": "none -> tmdb:3 -> tmdb:4"}, [9, 0])
        head = t.Side({}, [50, 0])
        judged = t.judge("de", base, head, {"inside"})
        self.assertEqual({"outside"}, set(judged.head.unsteady))
        self.assertEqual([], judged.flags)
        self.assertIn("not compared", "\n".join(t.render(judged)))

    def test_the_sides_lines_are_read_and_the_rows_carry_every_measure(self) -> None:
        side = t.side_of(["key\tfilms\ttakes", "V\x1eT\tnone -> tmdb:1 -> tmdb:2\tline", ""], ["apply\tservedNone", "1\t3", "2\t0"])
        self.assertEqual(t.Side({"V\x1eT": "none -> tmdb:1 -> tmdb:2"}, [3, 0]), side)
        rows = t.rows(t.judge("es", t.Side({}, [3, 0]), side, None))
        self.assertIn(["new-unsteady", "0", "1"], rows)
        self.assertIn(["served-none-area", "3", "3"], rows)
        self.assertIn(["new", "V\x1eT", "none -> tmdb:1 -> tmdb:2"], rows)

    def test_the_takes_checks_texts_are_judged_only_when_both_sides_wrote_one(self) -> None:
        base = "kind\tcountry\tkey\tvalue\ttakes\nnone\tpl\t1\t3\t\n"
        head = base + "unsteady\tpl\tV\x1eT\tnone -> tmdb:1 -> tmdb:2\tline\n"
        self.assertIsNone(t.judged_texts("pl", "", head))
        self.assertEqual([], t.verdict_lines(None, "::error::"))
        judged = t.judged_texts("pl", base, head)
        self.assertTrue(judged is not None and judged.failed)
        failed = [line for line in t.verdict_lines(judged, "::error::pl: ") if "TRANSIENT FAILED" in line]
        self.assertEqual(["::error::pl: TRANSIENT FAILED pl: 1 listing(s)"], [line[:len("::error::pl: TRANSIENT FAILED pl: 1 listing(s)")] for line in failed])

    def test_a_ratchet_transient_file_is_read_per_country_and_its_figures_are_json(self) -> None:
        lines = ["kind\tcountry\tkey\tvalue\ttakes", "none\tes\t1\t3\t", "none\tes\t2\t0\t", "none\tpl\t1\t9\t",
                 "unsteady\tes\tV\x1eT\tnone -> tmdb:1 -> tmdb:2\tline", "unsteady\tpl\tOther\tnone -> tmdb:5 -> tmdb:6\tline"]
        side = t.side_of_ratchet("\n".join(lines) + "\n", "es")
        self.assertEqual(t.Side({"V\x1eT": "none -> tmdb:1 -> tmdb:2"}, [3, 0]), side)
        figures = t.figures(t.judge("es", t.Side({}, [3, 0]), side, None))
        self.assertTrue(figures["failed"])
        self.assertEqual({"base": 0, "head": 1}, figures["measures"]["new-unsteady"])
        self.assertEqual({"V\x1eT": "none -> tmdb:1 -> tmdb:2"}, figures["new"])


if __name__ == "__main__":
    unittest.main()
