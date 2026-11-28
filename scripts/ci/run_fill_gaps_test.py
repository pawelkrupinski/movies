"""run_fill_gaps.py's cases, on an in-memory disk, a scripted clock and recorded processes."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable, List, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_fill_gaps as rfg  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"RUNNER_TEMP": "/tmp/r", "GITHUB_WORKSPACE": "/ws", "KINOWO_CONVERGENCE_PIN_CORPUS_RUN": "812", "FILL_SECONDS": "90",
       "JVM_OPTIONS": "-J-Xss2m  -J-XX:+UseG1GC"}


class Fill:
    def __init__(self, gaps: Tuple[int, str] = (0, "3\n"), sbt: int = 0, pack: int = 0) -> None:
        self.gaps, self.sbt, self.pack = gaps, sbt, pack
        self.files = Files.in_memory()
        self.streamed: List[Sequence[str]] = []
        self.events: List[str] = []
        self.said: List[str] = []
        self.times = [1000.0, 1010.0]

    def run(self) -> int:
        def capture(argv: Sequence[str]) -> Tuple[int, str]:
            self.events.append("gaps")
            return self.gaps

        def stream(argv: Sequence[str]) -> int:
            self.streamed.append(argv)
            self.events.append("pack" if "pack" in argv else "sbt")
            return self.pack if "pack" in argv else self.sbt

        def background(argv: Sequence[str]) -> Callable[[], None]:
            self.events.append("sampler on")
            return lambda: self.events.append("sampler off")
        return rfg.fill(["pl", "6g"], ENV, self.files, capture, stream, background, lambda: self.times.pop(0), self.said.append)


class FillTest(unittest.TestCase):
    def test_no_fetchable_gap_is_nothing_to_fetch(self) -> None:
        fill = Fill(gaps=(0, "0\n"))
        self.assertEqual((0, ["gaps"]), (fill.run(), fill.events))
        self.assertEqual(["[fill] the last leg listed no fetchable gap of this pair — nothing to fetch"], fill.said)

    def test_an_empty_count_is_no_gap_either(self) -> None:
        self.assertEqual(0, Fill(gaps=(0, "")).run())

    def test_a_listing_that_fails_fails_the_step(self) -> None:
        fill = Fill(gaps=(3, ""))
        self.assertEqual((1, ["gaps"]), (fill.run(), fill.events))

    def test_the_sbt_fetches_inside_the_steps_five_minutes_then_the_fill_is_packed(self) -> None:
        fill = Fill()
        self.assertEqual(0, fill.run())
        self.assertEqual(["gaps", "sampler on", "sbt", "pack", "sampler off"], fill.events)
        sbt = list(fill.streamed[0])
        self.assertEqual(["python3", "-I", "-B", rfg.BOUNDED, "270", "sbt", "-J-Xmx6g", "-J-Xss2m", "-J-XX:+UseG1GC",
                          "-J-Djdk.http.auth.tunneling.disabledSchemes="], sbt[:10])
        self.assertEqual("worker/Fixtures/runMain scripts.FillMissingFixtures pl /tmp/r/fill-refetch.tsv "
                         "/ws/test/resources/fixtures /tmp/r/fill-out/test/resources/fixtures 1090 fill-upload-source/refused.tsv",
                         sbt[10])
        self.assertEqual([rfg.FILL, "pack", "/tmp/r/fill-out", "fill-upload-source/fill.tar.zst"], list(fill.streamed[1]))
        self.assertTrue(fill.files.is_dir("fill-upload-source"))

    def test_the_gaps_are_listed_for_the_pinned_corpus_run(self) -> None:
        captured: List[Sequence[str]] = []
        rfg.fill(["pl", "6g"], ENV, Files.in_memory(), lambda argv: captured.append(argv) or (0, "0"), lambda argv: 0,
                 lambda argv: lambda: None, lambda: 0.0, print)
        self.assertEqual([rfg.FILL, "gaps", "pl", "812", "/tmp/r/fill-refetch.tsv"], list(captured[0]))

    def test_a_failed_sbt_packs_nothing_and_still_stops_the_sampler(self) -> None:
        fill = Fill(sbt=124)
        self.assertEqual(124, fill.run())
        self.assertEqual(["gaps", "sampler on", "sbt", "sampler off"], fill.events)

    def test_a_failed_pack_is_the_steps_status(self) -> None:
        self.assertEqual(5, Fill(pack=5).run())


if __name__ == "__main__":
    unittest.main()
