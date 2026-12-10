#!/usr/bin/env python3
"""gh_download.py's public-asset fetch: two fetches of one asset at once (two specs of one test run reading the same
pinned corpus) each land it whole, neither losing its temporary file to the other's rename."""
from __future__ import annotations

import os
import stat
import sys
import tempfile
import threading
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from vcs import gh_download  # noqa: E402

# A curl that writes its -o file, holds the transfer open a moment so two fetches overlap, and answers 200.
SLOW_CURL = """#!/bin/sh
out=""
while [ $# -gt 0 ]; do
  if [ "$1" = "-o" ]; then out="$2"; shift; fi
  shift
done
printf 'asset' > "$out"
sleep 0.5
printf 200
"""


class ConcurrentFetchTest(unittest.TestCase):
    def test_two_fetches_of_one_asset_at_once_both_land_it(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            curl = os.path.join(tmp, "curl")
            with open(curl, "w") as f:
                f.write(SLOW_CURL)
            os.chmod(curl, os.stat(curl).st_mode | stat.S_IEXEC)
            env = {**os.environ, "KINOWO_CURL": curl}
            dest = os.path.join(tmp, "archive", "scrapes-pl-573.tar.gz")
            results: List[object] = []

            def fetch() -> None:
                try:
                    results.append(gh_download.public_into(env, 30, "https://example.invalid/a", dest, "a"))
                except OSError as error:  # the shared temporary file renamed away by the other fetch
                    results.append(error)

            threads = [threading.Thread(target=fetch) for _ in range(2)]
            for thread in threads:
                thread.start()
            for thread in threads:
                thread.join()
            self.assertEqual(results, [gh_download.OK, gh_download.OK])
            with open(dest) as f:
                self.assertEqual(f.read(), "asset")
            self.assertEqual(sorted(os.listdir(os.path.dirname(dest))), ["scrapes-pl-573.tar.gz"])


class PureDecisionsTest(unittest.TestCase):
    def test_the_wait_for_a_spent_limit_is_its_reset_plus_slack_and_jitter_or_none(self) -> None:
        wait = gh_download.reset_wait
        self.assertEqual(105, wait(0, "1100\n", 1000, 600, 5, 0))
        self.assertEqual(112, wait(0, "1100", 1000, 600, 5, 7))
        self.assertEqual(5, wait(0, "900", 1000, 600, 5, 0))  # a reset already past: the slack alone
        self.assertIsNone(wait(0, "2000", 1000, 600, 5, 0))  # over max_wait away
        self.assertIsNone(wait(1, "1100", 1000, 600, 5, 0))  # gh failed
        self.assertIsNone(wait(0, "", 1000, 600, 5, 0))  # no limit is spent

    def test_a_download_part_goes_beside_its_destination_or_in_the_system_directory_for_stdout(self) -> None:
        self.assertEqual((None, ""), gh_download.part_place("-"))
        self.assertEqual(("out", "a.tgz."), gh_download.part_place("out/a.tgz"))
        self.assertEqual((".", "a.tgz."), gh_download.part_place("a.tgz"))

    def test_only_a_run_download_has_a_directory_to_empty_and_it_is_the_last_one_given(self) -> None:
        dirs = gh_download.run_download_dirs
        self.assertEqual(["b"], dirs(["run", "download", "1", "--dir", "a", "--dir", "b"]))
        self.assertEqual([], dirs(["release", "download", "t", "--dir", "a"]))
        self.assertEqual([], dirs(["run", "download", "1"]))

    def test_a_run_downloads_directory_is_emptied_files_directories_and_links_alike_and_a_missing_one_is_fine(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = os.path.join(tmp, "keep")
            os.makedirs(target)
            directory = os.path.join(tmp, "dl")
            os.makedirs(os.path.join(directory, "sub"))
            open(os.path.join(directory, "sub", "f"), "w").close()
            open(os.path.join(directory, "a"), "w").close()
            os.symlink(target, os.path.join(directory, "link"))
            gh_download.emptied(["run", "download", "1", "--dir", directory])
            gh_download.emptied(["run", "download", "1", "--dir", os.path.join(tmp, "missing")])
            self.assertEqual([], os.listdir(directory))
            self.assertTrue(os.path.isdir(target))


if __name__ == "__main__":
    unittest.main()
