#!/usr/bin/env python3
"""drift_diff.py: only a flip the head shows on a seed and its base does not fails; one both show is pre-existing
(backlog) and passes; one only the base shows is removed; a TEMPORARY flips-allow row passes a head-only flip; the same
identity code makes every flip pre-existing.

    python3 scripts/ci/drift_diff_test.py
"""
import os
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import drift_diff  # noqa: E402

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "drift_diff.py")
HEADER = "country\tseed\tvenue\trawTitle\tfilms\treasons\ttakes\tcause\n"


def tsv(rows, header=HEADER):
    path = os.path.join(tempfile.mkdtemp(), "f.tsv")
    with open(path, "w") as f:
        f.write(header + "".join("\t".join(r) + "\n" for r in rows))
    return path


def flip(venue, title, seed="8"):
    return ["de", seed, venue, title, "tmdb:1", "back to a film it left", "tmdb:1 [1 boot] -> none [4 scrape] -> tmdb:1 [8 fill]", "population"]


class DiffTest(unittest.TestCase):
    def run_diff(self, *args):
        res = subprocess.run([sys.executable, SCRIPT, "--cc", "de", "--seed", "8", *args], capture_output=True, text=True)
        return res.returncode, res.stdout

    def test_a_flip_both_show_is_pre_existing(self):
        code, out = self.run_diff("--head", tsv([flip("CinemaxX Regensburg", "Titans")]), "--base", tsv([flip("CinemaxX Regensburg", "Titans")]))
        self.assertEqual(code, 0)
        self.assertIn("      pre-existing (backlog): CinemaxX Regensburg | Titans [seed 8] -- in the base too, not failed; "
                      "not in the backlog yet: the explorer files it", out)
        self.assertTrue(out.endswith("new=0 pre-existing=1 removed=0\n"))

    def test_a_flip_the_head_adds_fails_named(self):
        code, out = self.run_diff("--head", tsv([flip("A", "x"), flip("B", "y")]), "--base", tsv([flip("A", "x")]))
        self.assertEqual(code, 1)
        self.assertIn("      B | y: tmdb:1 [1 boot] -> none [4 scrape] -> tmdb:1 [8 fill] [seed 8]\n", out)
        self.assertIn("new=1 pre-existing=1 removed=0", out)

    def test_a_quoted_raw_title_is_read_as_it_stands(self):
        """A raw title's `"` is a character: read as a CSV quote, head and base would name another listing."""
        title = '"Nosferatu" mit Live-Musik'
        code, out = self.run_diff("--head", tsv([flip("Kino", title)]), "--base", tsv([flip("Kino", title)]))
        self.assertEqual(code, 0)
        self.assertIn(f"pre-existing (backlog): Kino | {title} [seed 8]", out)
        new_out = os.path.join(tempfile.mkdtemp(), "new.tsv")
        self.run_diff("--head", tsv([flip("Kino", title)]), "--base", tsv([]), "--new-out", new_out)
        with open(new_out) as f:
            self.assertEqual(title, f.read().splitlines()[1].split("\t")[3], "written as it was read, unquoted")

    def test_other_seeds_rows_are_not_this_seeds(self):
        code, _ = self.run_diff("--head", tsv([flip("A", "x", "9")]), "--base", tsv([]))
        self.assertEqual(code, 0)

    def test_removed(self):
        code, out = self.run_diff("--head", tsv([]), "--base", tsv([flip("A", "x")]))
        self.assertEqual(code, 0)
        self.assertIn("      removed: A | x [seed 8]", out)

    def test_same_code_is_all_pre_existing(self):
        code, out = self.run_diff("--head", tsv([flip("A", "x")]), "--same-code")
        self.assertEqual(code, 0)
        self.assertIn("pre-existing=1", out)

    def test_temporary_allow_row_and_backlog_row(self):
        allow = tsv([["de", "*", "y", "TEMPORARY owner: a; remove when b; c"]], "country\tvenue\trawTitle\treason\n")
        backlog = tsv([["drift", "de", "8", "", "A", "x", "", "2026-11-02", "owner", "n"]],
                      "kind\tcountry\tseed\tslice\tvenue\trawTitle\ttakes\tfirstSeen\towner\tnote\n")
        code, out = self.run_diff("--head", tsv([flip("A", "x"), flip("B", "y")]), "--base", tsv([flip("A", "x")]),
                                  "--allow", allow, "--backlog", backlog)
        self.assertEqual(code, 0)
        self.assertIn("allow-listed (identity-flips-allow.tsv): B | y [seed 8]", out)
        self.assertIn("backlog: owner owner, first seen 2026-11-02", out)

    def test_a_struck_listing_is_said_struck_not_awaiting_the_explorer(self):
        backlog = tsv([], "kind\tcountry\tseed\tslice\tvenue\trawTitle\ttakes\tfirstSeen\towner\tnote\n")
        with open(os.path.join(os.path.dirname(backlog), "identity-flips-struck.tsv"), "w") as f:
            f.write("# struck\ncountry\tvenue\trawTitle\tdecision\nde\tA\tx\tOWNER-APPROVED 2026-11-09: a phantom\n")
        code, out = self.run_diff("--head", tsv([flip("A", "x")]), "--same-code", "--backlog", backlog)
        self.assertEqual(code, 0)
        self.assertIn("pre-existing (backlog): A | x [seed 8] -- in the base too, not failed; struck "
                      "(identity-flips-struck.tsv): OWNER-APPROVED 2026-11-09: a phantom", out)

    def test_unreadable_is_2(self):
        self.assertEqual(self.run_diff("--head", "/nonexistent", "--same-code")[0], 2)


class NewTableTest(unittest.TestCase):
    def test_the_header_then_each_new_flips_head_row_in_column_order(self):
        sys.path.insert(0, os.path.dirname(SCRIPT))
        import drift_diff
        head = {("v", "T"): {"country": "de", "seed": "8", "venue": "v", "rawTitle": "T", "takes": "x"}}
        self.assertEqual(drift_diff.new_table([("v", "T")], head),
                         [drift_diff.NEW_COLUMNS, ["de", "8", "v", "T", "", "", "x", ""]])
        self.assertEqual(drift_diff.new_table([], head), [drift_diff.NEW_COLUMNS])


class RowsOfACountryTest(unittest.TestCase):
    """The lists are read over rows already read: the country's, the backlog's drift kind alone."""
    ROWS = [{"country": "de", "venue": "v", "rawTitle": "A", "kind": "drift"},
            {"country": "pl", "venue": "v", "rawTitle": "B"},
            {"country": "de", "venue": "w", "rawTitle": "C", "kind": "other"},
            {"country": "de", "venue": "*", "rawTitle": "D"}]

    def test_allowed_is_the_countrys_listings(self):
        self.assertEqual(drift_diff.allowed("de", self.ROWS), [("v", "A"), ("w", "C"), ("*", "D")])

    def test_the_backlog_is_the_countrys_drift_rows_keyed_by_listing(self):
        self.assertEqual(set(drift_diff.backlog("de", self.ROWS)), {("v", "A"), ("*", "D")})

    def test_struck_is_the_countrys_rows_and_sits_beside_the_backlog(self):
        self.assertEqual(set(drift_diff.struck("pl", self.ROWS)), {("v", "B")})
        self.assertEqual(drift_diff.struck_path("/x/identity-flip-backlog.tsv"), "/x/identity-flips-struck.tsv")
        self.assertEqual(drift_diff.struck_path(""), "")

    def test_a_missing_file_has_no_rows(self):
        self.assertEqual(drift_diff.rows_if_present(""), [])
        self.assertEqual(drift_diff.rows_if_present(os.path.join(tempfile.mkdtemp(), "none.tsv")), [])
        self.assertEqual(len(drift_diff.rows_if_present(tsv([flip("v", "T")]))), 1)



class FlipsOfTest(unittest.TestCase):
    def test_the_first_row_of_a_listing_on_the_seed(self):
        rows = [dict(venue="v", rawTitle="T", seed="8", n="1"), dict(venue="v", rawTitle="T", seed="8", n="2"),
                dict(venue="w", rawTitle="T", seed="9")]
        self.assertEqual({("v", "T"): rows[0]}, drift_diff.flips_of(rows, "f.tsv", "8"))

    def test_rows_without_a_listing_are_refused(self):
        with self.assertRaises(ValueError):
            drift_diff.flips_of([dict(seed="8")], "f.tsv", "8")


if __name__ == "__main__":
    unittest.main()
