"""restore_green_corpus.py's cases, on seams that record instead of downloading."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import restore_green_corpus as rgc  # noqa: E402

ENV = {"CODE": "pl", "FIXTURE_RELEASE_TAG": "fixtures", "KINOWO_CONVERGENCE_CORPUS_RUN": "900"}


class Recorder:
    def __init__(self, present: List[bool], marker: str = "812 2026-11-20T01:02:03Z\n") -> None:
        self.present, self.marker = list(present), marker
        self.downloads: List[List[str]] = []
        self.unpacked: List[tuple] = []
        self.exported: List[str] = []
        self.log: List[str] = []

    def seams(self) -> rgc.Seams:
        def download(args: List[str]) -> bool:
            self.downloads.append(args)
            return self.present.pop(0)
        return rgc.Seams(download, lambda path: self.marker, lambda a, b: self.unpacked.append((a, b)),
                         self.exported.append, self.log.append)


class RestoreTest(unittest.TestCase):
    def restore(self, rec: Recorder, **env: str) -> None:
        rgc.restore({**ENV, **env}, "/work", rec.seams())

    def test_no_marker_yet_is_no_diff(self) -> None:
        rec = Recorder([False])
        self.restore(rec)
        self.assertEqual(1, len(rec.downloads))
        self.assertEqual([], rec.exported)
        self.assertIn("no corpus-green-pl.txt yet", rec.log[0])

    def test_the_marker_is_exported_and_the_archive_unpacked(self) -> None:
        rec = Recorder([True, True])
        self.restore(rec)
        self.assertEqual(["run", "download", "812", "--name", "scrape-fixtures-pl", "--dir", "green-archive"],
                         rec.downloads[1])
        self.assertEqual([("green-archive/scrapes-pl.tar.gz", "green-corpus")], rec.unpacked)
        self.assertEqual(["KINOWO_CONVERGENCE_GREEN_CORPUS_RUN=812",
                          "KINOWO_CONVERGENCE_GREEN_CORPUS_RECORDED_AT=2026-11-20T01:02:03Z",
                          "KINOWO_CONVERGENCE_GREEN_CORPUS_DIR=/work/green-corpus/test/resources/fixtures/corpus"],
                         rec.exported)

    def test_the_same_corpus_as_today_downloads_nothing_more(self) -> None:
        rec = Recorder([True])
        self.restore(rec, KINOWO_CONVERGENCE_CORPUS_RUN="812")
        self.assertEqual(1, len(rec.downloads))
        self.assertEqual("same corpus as today", rec.log[-1])
        self.assertEqual(2, len(rec.exported))

    def test_an_expired_archive_is_no_diff(self) -> None:
        rec = Recorder([True, False])
        self.restore(rec)
        self.assertEqual([], rec.unpacked)
        self.assertEqual(2, len(rec.exported))
        self.assertIn("no longer downloadable", rec.log[-1])


if __name__ == "__main__":
    unittest.main()
