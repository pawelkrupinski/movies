#!/usr/bin/env python3
"""Unit tests for the UK cinema discovery (stdlib unittest, no network, files in memory).

Run: python3 scripts/discover-cinemas/discover_test.py
"""
import contextlib
import io
import json
import unittest

import discover as d

KM_NORTH = 1 / 111.2    # degrees of latitude in a kilometre


def feature(identity, name, lat, lon, **tags):
    """A point as osmium exports it. Tag names take `__` for the colon."""
    properties = {"amenity": "cinema", "name": name, **{k.replace("__", ":"): v for k, v in tags.items()}}
    return {"type": "Feature", "id": identity, "geometry": {"type": "Point", "coordinates": [lon, lat]},
            "properties": {k: v for k, v in properties.items() if v is not None}}


def cinema(name, lat, lon=-3.2):
    return d.Cinema("node/1", name, lat, lon, "", "")


AYR = d.Venue("Odeon Cinema Ayr", 55.46, -3.2)


class ReadingTests(unittest.TestCase):
    def test_osmium_ids_become_openstreetmap_paths(self):
        # way 691696396's outline is w691696396, its area a1383392792; an odd area is a relation's.
        self.assertEqual([d.osm_path(i) for i in ("n5", "w691696396", "a1383392792", "r7", "a15")],
                         ["node/5", "way/691696396", "way/691696396", "relation/7", "relation/7"])

    def test_a_building_is_read_at_its_middle(self):
        square = feature("w9", "The Plaza", 0, 0)
        square["geometry"] = {"type": "Polygon", "coordinates": [[[0.0, 50.0], [0.0, 52.0], [2.0, 52.0], [2.0, 50.0]]]}
        found = d.cinema_of(square)
        self.assertEqual((found.lat, found.lon), (51.0, 1.0))

    def test_the_address_and_site_are_what_a_venues_row_needs(self):
        found = d.cinema_of(feature("n1", "Savoy", 53.4, -0.8, addr__housenumber="1", addr__street="Marshalls Walk",
                                    addr__city="Gainsborough", addr__postcode="DN21 2FR", contact__website="https://s"))
        self.assertEqual((found.address, found.website), ("1 Marshalls Walk, Gainsborough DN21 2FR", "https://s"))

    def test_unnamed_private_abandoned_and_other_features_are_no_cinema(self):
        for other in (feature("n1", None, 1, 1), feature("n1", "Home", 1, 1, access="private"),
                      feature("n1", "The Ritz", 1, 1, abandoned__building="yes"), feature("n1", "Bar", 1, 1, amenity="pub")):
            self.assertIsNone(d.cinema_of(other))

    def test_a_thin_extract_is_refused_not_read_as_nothing_new(self):
        with self.assertRaisesRegex(d.Unusable, "only 1 named cinemas"):
            d.cinemas_of([json.dumps(feature("n1", "Odeon", 55, -3))])

    def test_a_review_needs_a_known_status_a_reason_and_one_row(self):
        self.assertEqual(d.reviews_of("# header\nnode/1\tRitz\tclosed\tsince 2020\n"),
                         {"node/1": d.Review("Ritz", "closed", "since 2020")})
        for bad in ("node/1\tRitz\tshut\twhy", "node/1\tRitz\tclosed\t ", "node/1\tRitz\tclosed",
                    "node/1\tRitz\tclosed\ta\nnode/1\tRitz\tclosed\tb"):
            with self.assertRaises(d.Unusable):
                d.reviews_of(bad)


class MatchingTests(unittest.TestCase):
    def test_a_venue_at_the_same_place_is_ours_whatever_its_name(self):
        self.assertTrue(d.is_ours(cinema("The Old Plaza", AYR.lat + 0.1 * KM_NORTH), [AYR]))

    def test_near_by_it_takes_a_shared_telling_word(self):
        near = AYR.lat + 1 * KM_NORTH
        self.assertTrue(d.is_ours(cinema("Odeon", near), [AYR]))
        self.assertFalse(d.is_ours(cinema("Savoy Cinema", near), [AYR]))     # "cinema" tells nothing
        self.assertTrue(d.is_ours(cinema("Arts Centre Cinema", near), [AYR]))     # nothing to tell it by

    def test_a_branch_further_off_is_another_cinema(self):
        self.assertFalse(d.is_ours(cinema("Odeon", AYR.lat + 2 * KM_NORTH), [AYR]))

    def test_accents_and_apostrophes_do_not_split_a_name(self):
        self.assertEqual(d.telling_words("Duke\u0027s Cin\u00e9ma Beau S\u00e9jour"), {"dukes", "beau", "sejour"})


class RunTests(unittest.TestCase):
    def run_over(self, extra, reviewed=""):
        mapped = [feature(f"n{i}", "Odeon", AYR.lat, AYR.lon) for i in range(d.FEWEST_CINEMAS)] + extra
        files = d.tool_files.Files.in_memory()
        files.write_text("/uk.geojsonseq", "".join(json.dumps(f) + "\n" for f in mapped))
        files.write_text(d.VENUES, json.dumps([{"displayName": AYR.name, "lat": AYR.lat, "lon": AYR.lon}]))
        files.write_text(d.REVIEWED, reviewed)
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
            status = d.main(["--report-path", "/report.md", "/uk.geojsonseq"], files)
        return status, out.getvalue(), files.read_text_or("/report.md", "")

    def test_everything_listed_is_quiet(self):
        status, out, _ = self.run_over([])
        self.assertEqual(status, 0)
        self.assertNotIn("::warning::", out)

    def test_an_unlisted_cinema_alerts_by_name_with_what_wiring_needs(self):
        status, out, report = self.run_over([feature("n9001", "Savoy Gainsborough", 53.4, -0.8, website="https://s")])
        self.assertEqual(status, d.FOUND_NEW)
        self.assertIn("::warning::1 UK cinema(s)", out)
        self.assertIn("Savoy Gainsborough", out.split("::warning::")[1])
        self.assertIn("(53.4, -0.8) — https://s — https://www.openstreetmap.org/node/9001", report)

    def test_a_reviewed_one_does_not_alert_and_a_backlog_one_stays_listed(self):
        both = [feature("n9001", "Savoy", 53.4, -0.8), feature("n9002", "4D Ride", 53.4, -0.9)]
        status, _, report = self.run_over(both, "node/9001\tSavoy\tto-wire\topen\nnode/9002\t4D Ride\tnot-a-venue\tride\n")
        self.assertEqual(status, 0)
        self.assertIn("**Savoy**", report)
        self.assertNotIn("4D Ride", report)

    def test_a_bad_review_table_fails_the_run(self):
        self.assertEqual(self.run_over([], "node/1\tRitz\tshut\twhy\n")[0], 1)

    def test_the_committed_reviews_read(self):
        self.assertGreater(len(d.reviews_of(d.tool_files.Files.here().read_text(d.REVIEWED))), 0)


if __name__ == "__main__":
    unittest.main(verbosity=2)
