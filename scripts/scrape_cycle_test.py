#!/usr/bin/env python3
"""scripts/scrape-cycle: the quiet-family arithmetic as plain functions, and the tool black-box over a scratch copy of
scripts/ with a fake mongosh first on the PATH and the worker overlays written where infra/bin/fetch-gitops puts them.

    python3 scripts/scrape_cycle_test.py
"""
from __future__ import annotations

import json
import os
import sys
import unittest

sys.path[:0] = [os.path.dirname(os.path.abspath(__file__)), os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib")]
import scrape_cycle as cycle  # noqa: E402
from harness import cli_harness  # noqa: E402

H = 3600.0
OVERLAY = "root/infra/kubernetes/worker/overlays/{cc}/patch.yaml"


class QuietDelaysTest(unittest.TestCase):
    def test_a_lone_arrival_is_quiet_one_cycle_later(self) -> None:
        quiet = cycle.quiet_delays([("Der Grinch", 0.0), ("Other", 100 * H)], cycle_hours=10, settle_days=0)
        self.assertEqual(((10.0,), 1), (quiet.hours, quiet.unsettled))

    def test_an_arrival_within_a_cycle_pushes_the_family_s_quiet_on(self) -> None:
        arrivals = [("Der Grinch", 0.0), ("der grinch!", 6 * H), ("DER GRINCH", 12 * H), ("Later", 100 * H)]
        quiet = cycle.quiet_delays(arrivals, cycle_hours=10, settle_days=0)
        # one chain ending at 12 h, quiet at 22 h: 22, 16 and 10 h for its three arrivals; the newest is never quiet
        self.assertEqual(((10.0, 16.0, 22.0), 1), (quiet.hours, quiet.unsettled))

    def test_a_gap_of_a_cycle_starts_a_new_chain(self) -> None:
        quiet = cycle.quiet_delays([("A", 0.0), ("A", 10 * H), ("Z", 50 * H)], cycle_hours=10, settle_days=0)
        self.assertEqual(((10.0, 10.0), 1), (quiet.hours, quiet.unsettled))

    def test_the_settling_days_are_left_out(self) -> None:
        quiet = cycle.quiet_delays([("A", 0.0), ("B", 3 * 24 * H), ("Z", 9 * 24 * H)], cycle_hours=1, settle_days=2)
        self.assertEqual(1, quiet.delays.count)

    def test_the_family_folds_case_accents_and_punctuation(self) -> None:
        self.assertEqual(cycle.family_key("Amélie!"), cycle.family_key("AMELIE"))

    def test_the_configured_window_and_its_default(self) -> None:
        self.assertEqual(600, cycle.configured_window_minutes('  KINOWO_SCRAPE_FRESHNESS_MINUTES: "600"\n'))
        self.assertEqual(60, cycle.configured_window_minutes("KINOWO_OTHER: 1\n"))


def dataset() -> dict[str, object]:
    # four live venues 0..9 h old at the newest scrape and one dead one, 40 days old; three arrivals of one family
    venues = [100 * H - age * H for age in (0, 3, 6, 9, 960)]
    arrivals = [["Der Grinch", 0.0], ["Der Grinch", 72 * H], ["Der Grinch", 75 * H], ["Momo", 200 * H]]
    return {"venues": venues, "arrivals": arrivals}


class ScrapeCycleToolTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        self.copy_scripts("root")
        self.TOOL = self.path("root", "scripts", "scrape-cycle")
        with open(os.path.join(cli_harness.ROOT, "scripts", "scrape-cycle")) as source:
            self.write("root/scripts/scrape-cycle", source.read())
        os.chmod(self.TOOL, 0o755)
        self.write(OVERLAY.format(cc="de"), 'data:\n  KINOWO_SCRAPE_FRESHNESS_MINUTES: "600"\n')

    def test_it_reads_the_mirror_and_reports_the_cycle_and_the_quiet(self) -> None:
        self.fakes.program("mongosh", f"out({json.dumps(json.dumps(dataset()))})")
        done = self.run_tool("DE", "--dump", self.path("dump.json"))
        self.assertEqual(0, done.code, done.output)
        self.assertIn("de  CYCLE  configured 10.0 h; live venues 4 of 5 (scraped within 30 h), age p50 3.0 h", done.stdout)
        self.assertIn("older 1", done.stdout)
        # the 72 h and 75 h arrivals chain (3 h apart): quiet at 85 h, 13 and 10 h after them; Momo is the newest arrival
        self.assertIn("2 arrivals, delay p50 10.0 h p90 10.0 h p99 10.0 h; not yet quiet 1", done.stdout)
        (call,) = self.fakes.calls("mongosh")
        self.assertEqual(["--quiet"], call[:1])
        self.assertIn("kinowo_de_prod_mirror", call[1])
        self.assertEqual(dataset(), json.loads(self.read("dump.json"))["de"])

    def test_it_prints_from_a_dump_reading_nothing(self) -> None:
        self.write("dump.json", json.dumps({"de": dataset()}))
        done = self.run_tool("de", "--from", self.path("dump.json"), "--cycle-hours", "1")
        self.assertEqual(0, done.code, done.output)
        self.assertIn("one cycle of 1.0 h", done.stdout)
        self.assertEqual([], self.fakes.calls("mongosh"))

    def test_a_missing_overlay_names_fetch_gitops(self) -> None:
        self.write("dump.json", json.dumps({"uk": dataset()}))
        done = self.run_tool("uk", "--from", self.path("dump.json"))
        self.assertEqual(2, done.code, done.output)
        self.assertIn("infra/bin/fetch-gitops", done.stderr)

    def test_a_failed_mirror_read_fails_the_run(self) -> None:
        self.fakes.script("mongosh", "echo 'MongoServerSelectionError: connect ECONNREFUSED' >&2; exit 1")
        done = self.run_tool("de")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("de: the mirror read failed: MongoServerSelectionError", done.stderr)


if __name__ == "__main__":
    unittest.main()
