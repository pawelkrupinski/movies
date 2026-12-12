#!/usr/bin/env python3
"""identity_repro's corpus and coverage reads over an in-memory disk."""
from __future__ import annotations

import gzip
import json
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import identity_repro  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class FilesTest(unittest.TestCase):
    def test_matching_reads_the_gzipped_corpus(self) -> None:
        files = Files.in_memory()
        scrapes = [{"_id": "Rex Kino", "scrapedAt": "t", "films": [{"movie": {"title": "Alien"}}, {"movie": {"title": "Heat"}}]}]
        files.write_bytes("corpus.json.gz", gzip.compress(json.dumps(scrapes).encode()))
        self.assertEqual([identity_repro.Venue("Rex Kino", "t", ["Alien"])],
                         identity_repro.matching(files, "corpus.json.gz", "rex", "ali"))

    def test_recorded_at_is_empty_when_unreadable(self) -> None:
        files = Files.in_memory()
        files.write_text("cov.json", '{"recordedAt": "2026-12-01"}')
        self.assertEqual("2026-12-01", identity_repro.recorded_at(files, "cov.json"))
        self.assertEqual("", identity_repro.recorded_at(files, "missing.json"))


if __name__ == "__main__":
    unittest.main()
