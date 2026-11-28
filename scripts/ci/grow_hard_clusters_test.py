"""grow_hard_clusters.py's cases, on an in-memory disk and a ratchet that prints from a script."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable, List, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import grow_hard_clusters as ghc  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"GITHUB_STEP_SUMMARY": "/summary"}
FIXTURE = "test/resources/fixtures/corpus/pl-hard-clusters.tsv"


class Ratchet:
    def __init__(self, lines: List[str], status: int = 0) -> None:
        self.lines, self.status = lines, status
        self.argv: List[str] = []

    def __call__(self, argv: Sequence[str], on_line: Callable[[str], None]) -> int:
        self.argv = list(argv)
        for line in self.lines:
            on_line(line)
        return self.status


class GrowTest(unittest.TestCase):
    def grow(self, ratchet: Ratchet, log: "str | None" = "findings",
             changed: "List[str] | None" = None) -> Tuple[int, Files, List[str]]:
        files = Files.in_memory()
        said: List[str] = []
        if log is not None:
            files.write_text("/work/suite.log", log)
        files.write_text(FIXTURE, "rows\n")
        code = ghc.grow(["pl", "/work/suite.log", "pl-1"], ENV, files, ratchet,
                        lambda: [FIXTURE] if changed is None else changed, said.append)
        return code, files, said

    def test_a_missing_or_empty_suite_log_is_nothing_to_read(self) -> None:
        for log in (None, ""):
            ratchet = Ratchet([])
            code, _, said = self.grow(ratchet, log)
            self.assertEqual((0, [], ["no suite log — nothing to read"]), (code, ratchet.argv, said))

    def test_the_ratchet_runs_bounded_and_its_output_is_teed(self) -> None:
        ratchet = Ratchet(["one", "two"])
        _, files, said = self.grow(ratchet)
        self.assertEqual(["timeout", "20m", "scripts/hard-clusters.sh", "ratchet", "pl", "/work/suite.log"], ratchet.argv)
        self.assertEqual("one\ntwo\n", files.read_text(ghc.RATCHET_LOG))
        self.assertEqual(["one", "two"], said)

    def test_a_failed_ratchet_fails_the_step_and_offers_nothing(self) -> None:
        code, files, said = self.grow(Ratchet(["boom"], status=124))
        self.assertEqual(124, code)
        self.assertFalse(files.exists(ghc.OUT))
        self.assertIn("::warning::hard-cluster ratchet failed (exit 124)", said[-1])

    def test_changed_fixtures_are_offered_and_the_films_summarised(self) -> None:
        lines = ["noise", "  pl\tFilm A", "  de\tFilm B", "no-indent  pl x"]
        code, files, _ = self.grow(Ratchet(lines))
        self.assertEqual(0, code)
        self.assertEqual("rows\n", files.read_text("/work/hard-clusters-out/pl-hard-clusters.tsv"))
        summary = files.read_text("/summary")
        self.assertIn("### hard-cluster ratchet (pl)", summary)
        self.assertIn("`hard-clusters-pl-1` artifact", summary)
        self.assertIn("```\n  pl\tFilm A\n  de\tFilm B\n```", summary)

    def test_nothing_changed_means_no_summary(self) -> None:
        code, files, _ = self.grow(Ratchet(["x"]), changed=[])
        self.assertEqual((0, False), (code, files.exists("/summary")))

    def test_porcelain_paths_are_each_lines_second_field(self) -> None:
        self.assertEqual(["a/b.tsv", "c.tsv"], ghc.porcelain_paths("?? a/b.tsv\n M c.tsv\n\n"))

    def test_the_summary_names_at_most_forty_films(self) -> None:
        text = ghc.summary("pl", "n", "".join(f"  pl\tF{i}\n" for i in range(50)))
        self.assertEqual(40, text.count("  pl\tF"))


if __name__ == "__main__":
    unittest.main()
