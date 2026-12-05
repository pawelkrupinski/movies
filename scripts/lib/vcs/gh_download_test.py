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


if __name__ == "__main__":
    unittest.main()
