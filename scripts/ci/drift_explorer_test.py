#!/usr/bin/env python3
"""drift_explorer.py: the explorer picks seeds off the gate, publishes the flips no backlog row names, and agentctl's
filing appends each as a backlog row with its seed on the gate.

    python3 scripts/ci/drift_explorer_test.py
"""
import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import drift_explorer as explorer  # noqa: E402
import header_tsv  # noqa: E402

FLIPS = "country\tseed\tvenue\trawTitle\tfilms\treasons\ttakes\n"
BACKLOG = "# the backlog\n" + "\t".join(explorer.BACKLOG_COLUMNS) + "\n" \
          "drift\tde\t47\t\tCinemaxX Dammtor\tTitans\t\t2026-11-02\towner\tknown\n"
SEEDS = "# seeds\ncountry\tseed\tgroup\tadded\twhy\nde\t8\t1\t2026-11-04\tx\nde\t64\t2\t2026-11-04\ty\n"


class DriftExplorerTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.backlog = self.write("backlog.tsv", BACKLOG)
        self.seeds = self.write("seeds.tsv", SEEDS)

    def tearDown(self):
        self.tmp.cleanup()

    def write(self, name, text):
        path = os.path.join(self.tmp.name, name)
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)
        return path

    def test_picks_seeds_off_the_gate_the_same_for_the_same_salt(self):
        one = explorer.pick("de", 5, "41780196052", self.seeds)
        self.assertEqual(5, len(set(one)))
        self.assertFalse({8, 64} & set(one))
        self.assertTrue(all(3 <= s < 1000 for s in one))
        self.assertEqual(one, explorer.pick("de", 5, "41780196052", self.seeds))
        self.assertNotEqual(one, explorer.pick("de", 5, "other", self.seeds))

    def test_auto_picks_by_the_countrys_replay_cost(self):
        self.assertEqual(2, len(explorer.pick("de", "auto", "x", self.seeds)))
        self.assertEqual(12, len(explorer.pick("es", "auto", "x", self.seeds)))

    def test_a_countrys_auto_seeds_fit_its_row_at_the_slowest_pace_measured(self):
        # Identity drift explorer #78: three UK seeds at up to 26 min each ran past the step's 75 minutes.
        over = {cc: count * explorer.SLOWEST_SEED_MINUTES[cc] for cc, count in explorer.AUTO.items()
                if count * explorer.SLOWEST_SEED_MINUTES[cc] > explorer.ROW_MINUTES}
        self.assertEqual({}, over)

    def test_lowest_seed_rows_name_each_unknown_listing_once_at_its_lowest_seed(self):
        flips = [["de", "9", "V", "T", "f", "r", "x"], ["de", "4", "V", "T", "f", "r"], ["de", "3", "K", "T", "f", "r"]]
        rows = explorer.lowest_seed_rows({("de", "K", "T")}, flips, "2026-12-11", "ref")
        self.assertEqual([["V", "T", "de", "4", "2026-12-11", "ref", ""]], rows)

    def test_new_flips_leave_out_the_backlogs_listings_one_row_per_listing_its_lowest_seed(self):
        flips = self.write("flips-de.tsv", FLIPS
                           + "de\t311\tCinemaxX Dammtor\tTitans\t\t\ta -> b -> a\n"
                           + "de\t311\tCinemaxX Regensburg\tTitans\t\t\ta -> b -> a\n"
                           + "de\t77\tCinemaxX Regensburg\tTitans\t\t\tnone -> a -> none\n")
        rows = explorer.new_flips(self.backlog, "2026-11-05", "run:9/identity-drift-de-takes-drift-1", [flips])
        self.assertEqual([["CinemaxX Regensburg", "Titans", "de", "77", "2026-11-05", "run:9/identity-drift-de-takes-drift-1",
                           "none -> a -> none"]], rows)

    def test_a_struck_listing_is_never_filed_again(self):
        self.write("identity-flips-struck.tsv", "# struck\ncountry\tvenue\trawTitle\tdecision\n"
                   "de\tFilmwelt Grünstadt\tTitans\tOWNER-APPROVED 2026-11-09: a phantom\n")
        self.write("backlog.tsv", "\t".join(explorer.BACKLOG_COLUMNS) + "\n")
        flips = self.write("flips.tsv", FLIPS + "de\t20\tFilmwelt Grünstadt\tTitans\tf\tr\tt\nde\t20\tKino A\tX\tf\tr\tt\n")
        rows = explorer.new_flips(self.backlog, "2026-11-09", "r", [flips])
        self.assertEqual(["Kino A"], [r[0] for r in rows])
        asset = self.write("asset.tsv", "\t".join(explorer.NEW_HEADER) + "\n"
                           "Filmwelt Grünstadt\tTitans\tde\t20\t2026-11-09\tr\tt\n")
        self.assertEqual([], explorer.file(asset, self.backlog, self.seeds, "fixer"))
        self.assertEqual([], explorer.merge(self.backlog, [self.write("explore.tsv", "\t".join(explorer.NEW_HEADER) + "\n"
                                                                       "Filmwelt Grünstadt\tTitans\tde\t20\t2026-11-09\tr\tt\n")]))

    def test_a_file_that_is_no_flips_tsv_is_refused(self):
        with self.assertRaises(ValueError):
            explorer.new_flips(self.backlog, "2026-11-05", "", [self.write("x.tsv", "a\tb\n")])

    def test_merge_keeps_one_row_per_listing_its_lowest_seed_none_the_backlog_names(self):
        head = "\t".join(explorer.NEW_HEADER) + "\n"
        one = self.write("a.tsv", head + "Kino A\tX\tde\t90\t2026-11-05\tr1\tt\n" + "CinemaxX Dammtor\tTitans\tde\t5\td\tr1\tt\n")
        two = self.write("b.tsv", head + "Kino A\tX\tde\t40\t2026-11-05\tr2\tt\n")
        self.assertEqual([["Kino A", "X", "de", "40", "2026-11-05", "r2", "t"]], explorer.merge(self.backlog, [one, two]))

    def test_filing_appends_the_new_flips_and_their_seeds_once(self):
        asset = self.write("new-flips.tsv", "\t".join(explorer.NEW_HEADER) + "\n"
                           + "CinemaxX Regensburg\tTitans\tde\t77\t2026-11-05\trun:9/a\tnone -> a -> none\n"
                           + "CinemaxX Dammtor\tTitans\tde\t311\t2026-11-05\trun:9/a\tx\n")
        self.assertEqual(["filed de 77 CinemaxX Regensburg | Titans"], explorer.file(asset, self.backlog, self.seeds, "fixer"))
        rows = header_tsv.read(self.backlog)
        self.assertEqual(("drift", "de", "77", "CinemaxX Regensburg"), (rows[-1]["kind"], rows[-1]["country"], rows[-1]["seed"],
                                                                         rows[-1]["venue"]))
        self.assertIn(77, explorer.drift_seeds.fixed("de", path=self.seeds))
        self.assertEqual([], explorer.file(asset, self.backlog, self.seeds, "fixer"))  # filed already: nothing again
        self.assertEqual(2, len(header_tsv.read(self.backlog)))


class FlipRowsTest(unittest.TestCase):
    def test_the_rows_naming_a_listing_and_a_seed_and_none_of_an_empty_text(self):
        header = "\t".join(explorer.FLIP_COLUMNS) + "\n"
        text = header + "de\t8\tv\tT\r\n\t9\tv\tT\nde\tx\tv\tT\nde\t3\tv\n"
        self.assertEqual(explorer.flip_rows("f.tsv", text), [["de", "8", "v", "T"]])
        self.assertEqual(explorer.flip_rows("f.tsv", ""), [])

    def test_another_header_is_refused_naming_the_file(self):
        with self.assertRaisesRegex(ValueError, "f.tsv: not a flips TSV"):
            explorer.flip_rows("f.tsv", "a\tb\n")


class FilingTest(unittest.TestCase):
    """What filing an asset does, decided over its rows and the listings the backlog names: nothing is read or written."""

    ROWS = [{"country": "de", "venue": "v", "rawTitle": "A", "seed": "5", "firstSeen": "2026-12-01", "takes": "t", "slice": "r1"},
            {"country": "de", "venue": "v", "rawTitle": "A", "seed": "9"},
            {"country": "de", "venue": "w", "rawTitle": "B", "seed": "x"},
            {"country": "pl", "venue": "v", "rawTitle": "A", "seed": "7"}]

    def test_a_listing_is_filed_once_by_its_first_row_and_a_known_or_seedless_one_not_at_all(self):
        done = explorer.filing(self.ROWS, {("pl", "v", "A")}, "me")
        self.assertEqual(["filed de 5 v | A"], done.said)
        self.assertEqual([("de", 5, 'explorer: v "A"', "2026-12-01")], done.seeds)
        self.assertEqual(["drift", "de", "5", "", "v", "A", "t", "2026-12-01", "me"], done.rows[0][:9])
        self.assertIn("found on seed 5 (r1)", done.rows[0][9])

    def test_nothing_new_files_nothing(self):
        done = explorer.filing(self.ROWS[:1], {("de", "v", "A")}, "me")
        self.assertEqual(([], [], []), (done.rows, done.seeds, done.said))

    def test_a_backlog_row_is_tabbed_with_its_cells_cleaned(self):
        self.assertEqual("a\tb c\n", explorer.backlog_text([["a", "b\tc"]]))

    def test_an_empty_option_takes_its_default(self):
        self.assertEqual("d", explorer.opt({"x": ""}, "x", "d"))
        self.assertEqual("v", explorer.opt({"x": "v"}, "x", "d"))



class PureReadersTest(unittest.TestCase):
    def test_pick_beyond_leaves_the_gate_and_follows_the_salt(self):
        seeds = explorer.pick_beyond("de", 5, "s", {3, 4})
        self.assertEqual(5, len(seeds))
        self.assertFalse({3, 4} & set(seeds))
        self.assertEqual(seeds, explorer.pick_beyond("de", 5, "s", {3, 4}))
        self.assertEqual(2, len(explorer.pick_beyond("de", "auto", "s", set())))

    def test_merge_rows_keeps_each_listings_lowest_seed_and_skips_the_known(self):
        row = lambda seed, title: dict(zip(explorer.NEW_HEADER, ["Kino A", title, "de", seed, "d", "r", "t"]))
        merged = explorer.merge_rows({("de", "Kino A", "Known")}, [[row("50", "X"), row("40", "X"), row("9", "Known")], [row("41", "X")]])
        self.assertEqual([["Kino A", "X", "de", "40", "d", "r", "t"]], merged)


if __name__ == "__main__":
    unittest.main()
