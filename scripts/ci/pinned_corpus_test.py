#!/usr/bin/env python3
"""scripts/ci/pinned-corpus.sh, black-box, against a fake gh holding the convergence-fixtures pins and the
identity-recordings archive: the plan of pins, the countries' corpora laid into one directory of the identity cache and read from it the second time, a moved pin
laid over the old, a read that fails once asked again, and a read that keeps failing
or a missing archive asset or pin ending as an INFRASTRUCTURE error in the `Runner preflight` shape ci-why classifies."""
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
from typing import Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/pinned_corpus.py", "scripts/ci/pinned-corpus.sh")
# `release download <tag> --pattern P --dir D` copies the asset P from $STUB/<tag>/ (a glob pattern: every match).
# `$STUB/down` makes every read fail (502), `$STUB/blip` only the next one; each call is logged to $STUB/calls.
GH = r'''echo "$*" >> "$STUB/calls"
[ "$1 $2" = "release download" ] || exit 1
tag="$3"; shift 3
while [ "$#" -gt 0 ]; do case "$1" in --dir) dir="$2" ;; --pattern) pattern="$2" ;; esac; shift; done
[ -f "$STUB/down" ] && { echo "HTTP 502: Bad Gateway" >&2; exit 1; }
[ -f "$STUB/blip" ] && { rm -f "$STUB/blip"; echo "HTTP 500: Internal Server Error" >&2; exit 1; }
mkdir -p "$dir"; found=0
for f in "$STUB/$tag"/$pattern; do [ -f "$f" ] && { cp "$f" "$dir/"; found=1; }; done
[ "$found" = 1 ] || { echo "no assets match the file pattern" >&2; exit 1; }'''


class PinnedCorpusTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.fakes.script("gh", GH, shell="/usr/bin/env bash")
        self.write("convergence-fixtures/hermetic-uk.txt", "573 2026-10-20T13:35:30Z enrichment-uk-573.tar.zst\n")
        self.write("convergence-fixtures/hermetic-us.txt", "574 2026-10-21T13:35:30Z enrichment-us-574.tar.zst\n")
        self.pack("identity-recordings/scrapes-uk-573.tar.gz", "uk", "pinned uk")
        self.pack("identity-recordings/scrapes-uk-500.tar.gz", "uk", "older uk")

    def pack(self, archive: str, code: str, content: str) -> None:
        with tempfile.TemporaryDirectory(dir=self.work) as source:
            self.write(os.path.relpath(os.path.join(source, f"test/resources/fixtures/corpus/cinema-scrapes-{code}.json.gz"),
                                       self.work), content + "\n")
            os.makedirs(os.path.dirname(self.path(archive)), exist_ok=True)
            subprocess.run(["tar", "-czf", self.path(archive), "test"], cwd=source, check=True)

    def run_pinned(self, *args: str, extra: Optional[dict] = None) -> cli_harness.Done:  # type: ignore[type-arg]
        return self.run_tool(*args, env={"STUB": self.work, "GH_DOWNLOAD_BACKOFF": "0", "GH_DOWNLOAD_ATTEMPTS": "2",
                                         "KINOWO_IDENTITY_CACHE": self.path("cache"), **(extra or {})})

    def corpus_of(self, done: cli_harness.Done, code: str = "uk") -> str:
        with open(os.path.join(done.stdout.strip().splitlines()[-1], f"cinema-scrapes-{code}.json.gz")) as f:
            return f.read().strip()

    def test_plan_names_each_countrys_pinned_run(self) -> None:
        done = self.run_pinned("plan")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual({"uk": "573", "us": "574"}, json.loads(done.stdout.strip().split("corpus-pins=", 1)[1]))

    def test_plan_fails_open_when_the_pins_cannot_be_read(self) -> None:
        self.write("down", "")
        done = self.run_pinned("plan")
        self.assertEqual(0, done.code, done.output)
        self.assertNotIn("corpus-pins=", done.stdout)
        self.assertIn("::warning title=Runner preflight::", done.stderr)

    def test_fetch_lays_every_countrys_pinned_corpus_in_one_directory_and_reads_it_from_there_next_time(self) -> None:
        self.pack("identity-recordings/scrapes-us-574.tar.gz", "us", "pinned us")
        done = self.run_pinned("fetch", "uk", "us")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(("pinned uk", "pinned us"), (self.corpus_of(done), self.corpus_of(done, "us")))
        self.assertTrue(done.stdout.strip().endswith(os.path.join("cache", "pinned-corpus", "pair", "test", "resources", "fixtures", "corpus")))
        self.write("down", "")  # nothing is read again: the directory already holds the pins' corpora
        again = self.run_pinned("fetch", "--pins", json.dumps({"uk": "573", "us": "574"}), "uk", "us")
        self.assertEqual(0, again.code, again.output)

    def test_fetch_reads_the_runs_pins_it_is_given_and_lays_a_moved_pin_over_the_old_corpus(self) -> None:
        self.assertEqual("pinned uk", self.corpus_of(self.run_pinned("fetch", "uk")))
        moved = self.run_pinned("fetch", "--pins", json.dumps({"uk": "500"}), "uk")
        self.assertEqual(("older uk", 0), (self.corpus_of(moved), moved.code), moved.output)

    def test_a_read_that_fails_once_is_asked_again(self) -> None:
        self.write("blip", "")
        done = self.run_pinned("fetch", "uk")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("pinned uk", self.corpus_of(done))

    def test_a_read_that_keeps_failing_is_an_infrastructure_error(self) -> None:
        self.write("down", "")
        done = self.run_pinned("fetch", "--pins", json.dumps({"uk": "573"}), "uk")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("::error title=Runner preflight::INFRASTRUCTURE, not a test result:", done.stderr)

    def test_a_pin_with_no_archived_corpus_is_an_infrastructure_error_naming_it(self) -> None:
        done = self.run_pinned("fetch", "us")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("us's corpus of recording 574 could not be fetched", done.stderr)
        self.assertIn("Runner preflight", done.stderr)

    def test_a_country_with_no_pin_is_an_infrastructure_error(self) -> None:
        done = self.run_pinned("fetch", "es")
        self.assertEqual(1, done.code, done.output)
        self.assertIn("no recording is pinned for es", done.stderr)

    def test_usage(self) -> None:
        self.assertEqual(64, self.run_pinned("fetch", "xx").code)
        self.assertEqual(64, self.run_pinned("fetch").code)
        self.assertEqual(64, self.run_pinned().code)


class PinsTest(unittest.TestCase):
    def setUp(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import pinned_corpus
        self.pinned = pinned_corpus

    def test_the_pins_given_win_over_the_ones_loaded(self) -> None:
        self.assertEqual({"pl": "1"}, self.pinned.pins_or({"pl": "1"}, lambda: {"pl": "2"}))
        self.assertEqual({}, self.pinned.pins_or({}, lambda: {"pl": "2"}))
        self.assertEqual({"pl": "2"}, self.pinned.pins_or(None, lambda: {"pl": "2"}))

    def test_a_country_without_a_pin_is_unreadable(self) -> None:
        self.assertEqual("528", self.pinned.pinned_run({"pl": "528"}, "pl"))
        with self.assertRaises(self.pinned.Unreadable):
            self.pinned.pinned_run({"pl": ""}, "pl")

    def test_a_pin_is_the_first_word_of_the_first_line_and_an_empty_file_pins_nothing(self) -> None:
        self.assertEqual({"pl": "528", "de": "77"}, self.pinned.pins_of(
            {"pl": "528 2026-12-01 tree\nignored", "de": "77", "uk": "", "us": "\n99"}))


if __name__ == "__main__":
    unittest.main()
