"""pack_corpus.py's cases, on an in-memory disk and a recorded tar."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import pack_corpus as pc  # noqa: E402
from seams.tool_files import Files  # noqa: E402

CORPUS = "/work/test/resources/fixtures/corpus"


class PackTest(unittest.TestCase):
    def test_the_six_corpus_files_are_always_named_in_order(self) -> None:
        command = pc.archive_command("pl", Files.in_memory())
        self.assertEqual(["tar", "-czf", "scrape-archive/scrapes-pl.tar.gz"], command[:3])
        self.assertEqual(["cinema-scrapes-pl.json.gz", "prod-coverage-pl.json", "prod-films-pl.json.gz",
                          "cinema-scrapes-pl-sample.json.gz", "prod-coverage-pl-sample.json", "prod-films-pl-sample.json.gz"],
                         [os.path.basename(path) for path in command[3:]])
        self.assertTrue(all(path.startswith("test/resources/fixtures/corpus/") for path in command[3:]))

    def test_only_the_prod_inputs_the_recorder_read_are_added(self) -> None:
        files = Files.in_memory()
        files.write_text(f"{CORPUS}/prod-pins-de.json", "{}")
        files.write_text(f"{CORPUS}/prod-retained-de.json.gz", "x")
        files.write_text(f"{CORPUS}/prod-lookups-pl.json.gz", "not this country's")
        tail = [os.path.basename(path) for path in pc.archive_command("de", files)[9:]]
        self.assertEqual(["prod-pins-de.json", "prod-retained-de.json.gz"], tail)

    def test_the_archive_is_made_and_listed(self) -> None:
        files, ran = Files.in_memory(), []  # type: Files, List[Sequence[str]]
        self.assertEqual(0, pc.pack("pl", files, lambda argv: ran.append(argv) or 0))
        self.assertTrue(files.is_dir("scrape-archive"))
        self.assertEqual(["tar", "ls"], [argv[0] for argv in ran])

    def test_a_missing_corpus_file_fails_the_step_without_listing(self) -> None:
        ran: List[Sequence[str]] = []
        self.assertEqual(2, pc.pack("pl", Files.in_memory(), lambda argv: ran.append(argv) or 2))
        self.assertEqual(1, len(ran))


if __name__ == "__main__":
    unittest.main()
