#!/usr/bin/env python3
"""drift_seeds.py: the convergence legs' takes-drift row replays a rotating group of its FIXED seeds (drift-gate-seeds.tsv)
-- or the seeds a dispatch pins; the explorer grows the set (`add`); and a red listing's drift slice is found.

    python3 scripts/ci/drift_seeds_test.py
"""
import gzip
import json
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import drift_seeds as ds  # noqa: E402
from harness.cli_harness import commit_all, scratch_repo  # noqa: E402

SCRIPT = os.path.join(HERE, "drift_seeds.py")


class PinsTest(unittest.TestCase):
    def test_forms(self):
        self.assertEqual(ds.parse_pins(""), (None, None))
        self.assertEqual(ds.parse_pins("37,38"), (37, 38))
        self.assertEqual(ds.parse_pins("37"), (37, None))
        self.assertEqual(ds.parse_pins(",38"), (None, 38))

    def test_malformed(self):
        for bad in ("a,b", "0", "1,2,3", "-3"):
            with self.assertRaises(ValueError, msg=bad):
                ds.parse_pins(bad)

    def test_unpinned_rows_replay_their_fixed_set(self):
        self.assertEqual(ds.resolve(5, ""), (None, None))

    def test_the_two_rows_never_share_a_pin(self):
        with self.assertRaises(ValueError):
            ds.resolve(5, "3,3")


class FixedSetTest(unittest.TestCase):
    """FIXED SEEDS IN ROTATING GROUPS: a row replays one group of the seeds drift-gate-seeds.tsv assigns its country;
    `add` grows the set."""

    def setUp(self):
        self.path = os.path.join(tempfile.mkdtemp(), "seeds.tsv")
        with open(self.path, "w") as f:
            f.write("# comment\ncountry\tseed\tgroup\tadded\twhy\nde\t8\t1\t2026-11-04\tTitans\nde\t64\t2\t2026-11-04\tBuddies\n"
                    "es\t1\t1\t2026-11-04\tspread\nes\t23\t1\t2026-11-04\tspread\n")

    def test_a_groups_seeds_and_every_groups(self):
        self.assertEqual(ds.seeds_of("de", "1", "", self.path), [8])
        self.assertEqual(ds.seeds_of("de", "2", "", self.path), [64])
        self.assertEqual(ds.seeds_of("es", "1", "", self.path), [1, 23])
        self.assertEqual(ds.seeds_of("es", "2", "", self.path), [])
        self.assertEqual(ds.seeds_of("de", "all", "", self.path), [8, 64])
        self.assertEqual(ds.seeds_of("de", "", "", self.path), [8, 64])

    def test_a_pin_replaces_the_group(self):
        self.assertEqual(ds.seeds_of("de", "1", "37,", self.path), [37])
        self.assertEqual(ds.seeds_of("de", "2", "37,38", self.path), [37, 38])

    def test_add_goes_to_the_emptier_group_once(self):
        self.assertTrue(ds.add("es", 9, "Kino X | Y", "2026-11-05", self.path))
        self.assertEqual(ds.seeds_of("es", "2", "", self.path), [9])
        self.assertFalse(ds.add("es", 9, "again", "2026-11-05", self.path))
        self.assertTrue(ds.add("pl", 3, "new country", "2026-11-05", self.path))
        self.assertEqual(ds.fixed("pl", None, self.path), [3])
        self.assertEqual(ds.fixed("pl", 1, self.path), [3])
        for seed in (10, 11, 12):
            self.assertTrue(ds.add("de", seed, "Kino | X", "2026-11-07", self.path))
        self.assertEqual(sorted(len(ds.fixed("de", g, self.path)) for g in (1, 2)), [2, 3])

    def test_the_row_to_append_is_decided_over_the_text_alone(self):
        text = "country\tseed\tgroup\tdate\twhy\nde\t8\t1\t\t\nde\t64\t2\t\t\n"
        self.assertIsNone(ds.row_to_append(text, "de", 8, "again", "2026-12-11"))
        self.assertEqual("de\t9\t1\t2026-12-11\ta b\n", ds.row_to_append(text, "de", 9, " a   b ", "2026-12-11"))
        self.assertEqual("\nes\t3\t1\td\tw\n", ds.row_to_append(text.rstrip("\n"), "es", 3, "w", "d"))
        self.assertEqual([8, 9], ds.fixed_in(ds.seed_rows_in(text + "de\t9\t1\t\t\nde\t8\t1\t\t\n"), "de", 1))

    def test_malformed_row(self):
        for bad in ("de\tx\t1\t\t\n", f"de\t5\t{ds.GROUPS + 1}\t\t\n", "de\t5\t0\t\t\n"):
            with open(self.path, "a") as f:
                f.write(bad)
            with self.assertRaises(ValueError, msg=bad):
                ds.read_set(self.path)
            self.setUp()

    def test_a_file_from_before_the_groups_reads_its_rows_as_groups(self):
        with open(self.path, "w") as f:
            f.write("country\tseed\trow\tadded\twhy\nde\t8\t1\t\t\nde\t64\t2\t\t\nde\t581\t3\t\t\n")
        self.assertEqual((ds.fixed("de", 1, self.path), ds.fixed("de", 2, self.path)), ([8, 581], [64]))

    def test_the_committed_set_is_readable_and_covers_every_country_in_every_group(self):
        for cc in ("pl", "de", "uk", "es", "us"):
            for group in range(1, ds.GROUPS + 1):
                self.assertTrue(ds.fixed(cc, group), f"{cc} group {group}")


class RotationTest(unittest.TestCase):
    """THE ROTATION: a country's row turns through its groups, drift run by drift run; every seed is replayed within
    GROUPS runs, a red group is replayed until it passes, and an unread previous group replays every group."""

    def test_every_seed_is_covered_within_k_runs_from_any_start(self):
        committed = {cc: set(ds.fixed(cc)) for cc in ("pl", "de", "uk", "es", "us")}
        for cc, every in committed.items():
            for start in [None, ("all", "success")] + [(str(g), "success") for g in range(1, ds.GROUPS + 1)]:
                previous, seen = start, set()
                for _ in range(ds.GROUPS):
                    group = ds.next_group(previous)
                    seen |= set(ds.seeds_of(cc, group))
                    previous = (group, "success")
                self.assertEqual(seen, every, f"{cc} from {start}")

    def test_the_groups_turn_and_a_red_one_repeats(self):
        self.assertEqual(ds.next_group(("1", "success")), "2")
        self.assertEqual(ds.next_group((str(ds.GROUPS), "success")), "1")
        self.assertEqual(ds.next_group(("all", "success")), "1")
        self.assertEqual(ds.next_group(("2", "failure")), "2")
        self.assertEqual(ds.next_group(("2", "timed_out")), "2")
        self.assertEqual(ds.next_group(("all", "failure")), "all")

    def test_an_unread_group_replays_every_group(self):
        self.assertEqual(ds.next_group(None), "all")
        self.assertEqual(ds.next_group(("", "success")), "all")

    def test_a_job_names_its_group_in_a_step(self):
        job = {"name": "leg (germany) / takes-drift (germany)",
               "steps": [{"name": "Set up job"}, {"name": "Check that the incremental state ends where a whole resolve "
                                                          "does (seed group 2)"}]}
        self.assertEqual(ds.group_of_job(job), "2")
        self.assertEqual(ds.group_of_job({"steps": [{"name": "x (seed group all)"}]}), "all")
        self.assertEqual(ds.group_of_job({"name": "takes-drift-1 (germany)", "steps": []}), "")

    def test_groups_parse_and_format(self):
        self.assertEqual(ds.parse_groups("de:1, uk:all"), {"de": "1", "uk": "all"})
        self.assertEqual(ds.format_groups({"de": "1", "uk": "all"}), "de:1,uk:all")
        self.assertEqual(ds.parse_groups(""), {})
        for bad in ("de", "de:9", ":1"):
            with self.assertRaises(ValueError, msg=bad):
                ds.parse_groups(bad)


class CommandTest(unittest.TestCase):
    def run_script(self, *args):
        return subprocess.run([sys.executable, SCRIPT, *args], capture_output=True, text=True)

    def test_outputs_for_github_output(self):
        res = self.run_script("outputs", "--run-number", "2", "--pins", "", "--drift-only", "false")
        self.assertEqual(res.stdout, "drift-seed-1=\ndrift-seed-2=\n")
        res = self.run_script("outputs", "--run-number", "2", "--pins", ",40", "--drift-only", "true")
        self.assertEqual(res.stdout, "drift-seed-1=\ndrift-seed-2=40\n")

    def test_seeds_of_a_group(self):
        self.assertEqual(self.run_script("seeds", "--cc", "de", "--group", "1", "--pins", "37,38").stdout.split(), ["37", "38"])
        one = self.run_script("seeds", "--cc", "de", "--group", "1").stdout.split()
        every = self.run_script("seeds", "--cc", "de").stdout.split()
        self.assertTrue(one and set(one) < set(every))

    def test_malformed_exits_2(self):
        self.assertEqual(self.run_script("seeds", "--cc", "de", "--group", "9").returncode, 2)
        self.assertEqual(self.run_script("seeds", "--cc", "de", "--group", "0").returncode, 2)
        self.assertEqual(self.run_script("pins", "x").returncode, 2)
        self.assertEqual(self.run_script("pins", "5").stdout.strip(), "5,")


class SlicesTest(unittest.TestCase):
    def test_a_red_listing_names_its_slice(self):
        with tempfile.TemporaryDirectory() as tmp:
            for name, core in (("metropol-madoka-1", ["P\0Metropol\0Madoka\0"]),
                               ("dammtor-titans-2", ["N\0Dammtor\0https://x\0Titans"]),
                               ("other-3", ["N\0Other\0https://y\0Else"])):
                d = os.path.join(tmp, "drift-slices", "de", name)
                os.makedirs(d)
                with gzip.open(os.path.join(d, "slice.json.gz"), "wt") as f:
                    json.dump({"country": "de", "core": core, "context": []}, f)
            tsv = os.path.join(tmp, "flips-de.tsv")
            with open(tsv, "w") as f:
                f.write("country\tseed\tvenue\trawTitle\tfilms\treasons\ttakes\n")
                f.write("de\t37\tMetropol\tMadoka\ta|b\tr\tt\n")
                f.write("de\t37\tDammtor\tTitans\ta|b\tr\tt\n")
            found = ds.slices("de", tmp, [tsv, os.path.join(tmp, "missing.tsv")])
            self.assertEqual([os.path.basename(p) for p in found], ["dammtor-titans-2", "metropol-madoka-1"])
            self.assertEqual(ds.slices("uk", tmp, [tsv]), [])

    def test_the_committed_slices_are_readable(self):
        root = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                            "test", "resources", "fixtures")
        with tempfile.TemporaryDirectory() as tmp:
            tsv = os.path.join(tmp, "flips-de.tsv")
            with open(tsv, "w") as f:
                f.write("country\tseed\tvenue\trawTitle\n" "de\t3\tMetropol-Kino-Center\tMadoka Magica - Der Film: Rebellion\n")
            self.assertTrue(any("metropol-madoka" in p for p in ds.slices("de", root, [tsv])))


class SparseCheckoutTest(unittest.TestCase):
    """The convergence preflight checks out scripts/ci and .github alone (#987): the seed file is read from HEAD."""

    def test_seeds_are_read_from_head_when_the_checkout_leaves_the_seed_file_out(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = os.path.join(tmp, "repo")
            env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
            env.update(GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
            scratch_repo(repo)
            os.makedirs(os.path.join(repo, "scripts/ci"))
            os.makedirs(os.path.join(repo, "test/resources/fixtures"))
            for tool in (SCRIPT, os.path.join(os.path.dirname(SCRIPT), "ci_machine.py"),
                         os.path.join(os.path.dirname(SCRIPT), "cli_options.py")):   # scripts/ci alone, as the sparse checkout has it
                with open(tool) as f, open(os.path.join(repo, "scripts/ci", os.path.basename(tool)), "w") as out:
                    out.write(f.read())
            seeds = os.path.join(repo, "test/resources/fixtures/drift-gate-seeds.tsv")
            with open(seeds, "w") as f:
                f.write("country\tseed\tgroup\tadded\twhy\nde\t8\t1\t2026-11-01\tx\nde\t581\t2\t2026-11-06\ty\n")
            commit_all(repo, "seeds")
            os.remove(seeds)
            seeds = subprocess.run([sys.executable, os.path.join(repo, "scripts/ci/drift_seeds.py"), "seeds", "--cc", "de"],
                                   env=env, check=True, capture_output=True, text=True).stdout.split()
            self.assertEqual(["8", "581"], seeds)


class AddSeedTest(unittest.TestCase):
    setUp = FixedSetTest.setUp

    def test_the_date_is_today_unless_given_and_a_seed_below_one_is_refused(self):
        self.assertEqual(ds.add_seed({"cc": "pl", "seed": "3", "file": self.path}, "2026-11-28"), "added")
        self.assertEqual(ds.add_seed({"cc": "pl", "seed": "3", "file": self.path}, "2026-11-28"), "already there")
        self.assertEqual(ds.add_seed({"cc": "pl", "seed": "4", "date": "2026-01-02", "file": self.path}, "2026-11-28"), "added")
        with open(self.path) as f:
            self.assertIn("pl\t3\t1\t2026-11-28\t", f.read())
        with self.assertRaisesRegex(ValueError, "seeds are positive"):
            ds.add_seed({"cc": "pl", "seed": "0"}, "2026-11-28")


class SliceSelectionTest(unittest.TestCase):
    def test_rows_with_both_columns_name_a_listing(self):
        texts = ["venue\trawTitle\nv\tT\n", "", "venue\tother\nw\tU\n"]
        self.assertEqual(ds.named_listings(texts), {("v", "T")})

    def test_a_slice_matches_when_one_core_listing_is_named(self):
        cores = {"a": ["N\0v\0url\0T"], "b": ["P\0w\0U\0"], "c": []}
        self.assertEqual(ds.matching_slices("r", {("v", "T")}, cores), [os.path.join("r", "a")])


class SeedHelpersTest(unittest.TestCase):
    def test_a_seed_must_be_positive_and_adding_says_what_happened(self) -> None:
        self.assertEqual(5, ds.positive_seed("5"))
        with self.assertRaises(ValueError):
            ds.positive_seed("0")
        self.assertEqual("added", ds.added_said(True))
        self.assertEqual("already there", ds.added_said(False))

    def test_the_seed_file_is_the_one_given_else_the_checkouts_else_heads(self) -> None:
        self.assertEqual("x.tsv", ds.seeds_source("x.tsv", False))
        self.assertEqual(ds.SEEDS_FILE, ds.seeds_source(None, True))
        self.assertEqual("", ds.seeds_source(None, False))

    def test_pins_are_the_seeds_a_dispatch_names(self) -> None:
        self.assertEqual([37, 38], ds.pinned_seeds("37,38"))
        self.assertEqual([], ds.pinned_seeds(""))


if __name__ == "__main__":
    unittest.main()
