#!/usr/bin/env python3
"""scripts/recording-diff, black-box (cli_harness): two cached recordings compared per country -- re-spelled listings,
the trees' origins judged from each run's own start, the manifests kept -- and a corpus-only comparison downloading the
scrape corpus alone. `gh` is a fake; the recordings are fabricated in a scratch cache. The same cases hold the shell
tool and its Python rewrite. Run: python3 scripts/recording_diff_cli_test.py"""
from __future__ import annotations

import glob
import gzip
import json
import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

FIXTURES = "recordings/%s/pair/test/resources/fixtures"
# The run starts it knows are 100 and 200; the corpus archive of a run is the 100 recording's, as a scrapes-uk tarball.
GH = """
import subprocess
if argv[:2] == ["api", "repos/pawelkrupinski/movies/actions/runs/100"] or argv[:2] == ["api", "repos/pawelkrupinski/movies/actions/runs/200"]:
    out("1970-01-01T00:00:00Z")
    exit(0)
if argv[:2] == ["run", "download"]:
    target = argv[argv.index("--dir") + 1]
    src = os.path.join(env["STUB_WORK"], "src")
    os.makedirs(os.path.join(src, "test/resources/fixtures/corpus"), exist_ok=True)
    subprocess.run(["cp", env["STUB_CORPUS"], os.path.join(src, "test/resources/fixtures/corpus/cinema-scrapes-uk.json.gz")], check=True)
    subprocess.run(["tar", "-czf", os.path.join(target, "scrapes-uk.tar.gz"), "-C", src, "test"], check=True)
    exit(0)
if argv[:2] == ["release", "download"]:
    err("no assets match the file pattern")   # the archive release holds none of these runs' corpora
exit(1)
"""


class RecordingDiffTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/recording_diff_cli.py", "scripts/recording-diff")

    def setUp(self) -> None:
        super().setUp()
        self.cache = self.path("cache")
        self.fakes.program("gh", GH)
        self.recording("100", "de", "Lieblingsmenschen - Die  Freundschaft", "www.cineworld.co.uk", False)
        self.recording("200", "de", "Lieblingsmenschen - Die Freundschaft", "www.cineworld.co.uk", True)

    def recording(self, run: str, cc: str, title: str, origin: str, refused: bool) -> None:
        """A recording in the cache: a one-venue corpus and its tree."""
        fixtures = os.path.join(self.cache, FIXTURES % run)
        os.makedirs(os.path.join(fixtures, "corpus"), exist_ok=True)
        os.makedirs(os.path.join(fixtures, f"enrichment-{cc}", origin, "path"), exist_ok=True)
        os.makedirs(os.path.join(fixtures, f"enrichment-{cc}", ".enrichment-cache"), exist_ok=True)
        with gzip.open(os.path.join(fixtures, "corpus", f"cinema-scrapes-{cc}.json.gz"), "wt") as out:
            json.dump([{"_id": "Astor Film Lounge", "films": [{"movie": {"title": title}, "showtimes": []}]}], out)
        for i in range(1, 26):
            with open(os.path.join(fixtures, f"enrichment-{cc}", origin, "path", f"r{i}"), "w") as f:
                f.write("{}\n")
            if refused:
                entry = f"GET https://{origin}/x{i}\nfailed\n1893456000000\n403\nGET\nrefused"
                with gzip.open(os.path.join(fixtures, f"enrichment-{cc}", ".enrichment-cache", f"e{i}.entry"), "wt") as f:
                    f.write(entry)

    def diff(self, *args: str) -> cli_harness.Done:
        corpus = os.path.join(self.cache, FIXTURES % "100", "corpus", "cinema-scrapes-de.json.gz")
        return self.run_tool(*args, env={"KINOWO_IDENTITY_CACHE": self.cache, "STUB_WORK": self.work,
                                         "STUB_CORPUS": corpus})

    def api_calls(self) -> int:
        return sum(1 for call in self.fakes.calls("gh") if call[0] == "api")

    def test_a_respelled_listing_and_a_refusing_origin_are_named_and_the_starts_are_asked_once(self) -> None:
        done = self.diff("100", "200", "--country", "DE")
        self.assertIn("RE-SPELLED (whitespace) at 1 venue", done.stdout)
        self.assertIn("REFUSING MORE", done.stdout)
        self.assertRegex(done.stdout, r"www\.cineworld\.co\.uk: 0/25 \(0%\) → 25/50 \(50%\)")
        self.assertEqual(2, len(glob.glob(os.path.join(self.cache, "recording-diff", "*-de.json"))))
        self.assertEqual(2, self.api_calls())
        self.diff("100", "200", "--country", "de")
        self.assertEqual(2, self.api_calls())

    def test_countries_is_the_same_flag(self) -> None:
        self.assertIn("RE-SPELLED (whitespace) at 1 venue", self.diff("100", "200", "--countries", "de").stdout)

    def test_a_country_no_tool_knows_is_a_usage_error(self) -> None:
        done = self.diff("100", "200", "--country", "de,xx")
        self.assertEqual(2, done.code)
        self.assertIn("unknown country xx", done.stderr)

    def test_title_shows_the_listing_one_by_one(self) -> None:
        done = self.diff("100", "200", "--country", "de", "--title", "lieblings")
        self.assertIn("«Lieblingsmenschen - Die  Freundschaft» → «Lieblingsmenschen - Die Freundschaft»: "
                      "RE-SPELLED (whitespace), fields alike", done.stdout)

    def test_corpus_only_downloads_only_the_missing_runs_scrape_corpus(self) -> None:
        os.makedirs(os.path.join(self.cache, FIXTURES % "300", "corpus"))
        with open(os.path.join(self.cache, FIXTURES % "200", "corpus", "cinema-scrapes-de.json.gz"), "rb") as f:
            data = f.read()
        with open(os.path.join(self.cache, FIXTURES % "300", "corpus", "cinema-scrapes-uk.json.gz"), "wb") as f:
            f.write(data)
        done = self.diff("300", "400", "--country", "uk", "--corpus-only")
        calls: List[List[str]] = self.fakes.calls("gh")
        self.assertIn(["run", "download", "400", "-R", "pawelkrupinski/movies", "--name", "scrape-fixtures-uk"],
                      [c[:7] for c in calls])
        self.assertIn("ORIGINS: not compared", done.stdout)
        self.assertIn("RE-SPELLED (whitespace) at 1 venue", done.stdout)

    def test_a_run_id_that_is_not_one_is_refused(self) -> None:
        self.assertEqual(2, self.diff("100", "abc").code)

    def test_a_run_whose_start_cannot_be_read_fails_comparing_nothing(self) -> None:
        self.recording("600", "de", "Lieblingsmenschen", "www.cineworld.co.uk", False)
        done = self.diff("100", "600", "--country", "de")
        self.assertEqual(1, done.code)
        self.assertNotRegex(done.stdout, "RE-SPELLED|REFUSING")
        self.assertIn("could not read run 600's start", done.stderr)

    def test_a_corpus_that_cannot_be_downloaded_fails_said(self) -> None:
        done = self.diff("300", "700", "--country", "de", "--corpus-only")
        self.assertEqual(1, done.code)
        self.assertIn("de: not compared", done.stderr)

    def test_no_arguments_is_a_usage_error_and_help_prints_the_usage(self) -> None:
        self.assertEqual(2, self.diff().code)
        helped = self.diff("--help")
        self.assertEqual(0, helped.code)
        self.assertIn("recording-diff <runA> <runB>", helped.stdout)


if __name__ == "__main__":
    unittest.main()
