"""run_convergence_bisect.py's cases, on an in-memory disk and scripted bisect tools."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_convergence_bisect as rcb  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"RUNNER_TEMP": "/tmp/r", "COUNTRY": "pl", "WORKFLOW": "Convergence", "BAD": "bad123",
       "GITHUB_OUTPUT": "/out", "GITHUB_STEP_SUMMARY": "/summary"}
TOOLS = "/tmp/r/bisect"


class Bisect:
    def __init__(self, last_green: Tuple[int, str] = (0, "good456\n"), bisect_status: int = 0, first_bad: "str | None" = None) -> None:
        self.files = Files.in_memory()
        for source in rcb.TOOLS:
            self.files.write_text(source, "#!/bin/bash\n" if source.endswith(".sh") else "data\n")
        self.last_green, self.bisect_status, self.first_bad = last_green, bisect_status, first_bad
        self.calls: List[Tuple[List[str], Mapping[str, str]]] = []
        self.said: List[str] = []

    def run(self) -> int:
        def capture(argv: Sequence[str], extra: Mapping[str, str]) -> Tuple[int, str]:
            self.calls.append((list(argv), extra))
            return self.last_green

        def stream(argv: Sequence[str], extra: Mapping[str, str]) -> int:
            self.calls.append((list(argv), extra))
            if argv[1] == "bisect" and self.first_bad is not None:
                self.files.write_text(extra["FIRST_BAD_FILE"], self.first_bad)
            return self.bisect_status if argv[1] == "bisect" else 0
        return rcb.bisect(ENV, self.files, capture, stream, self.said.append)


class BisectTest(unittest.TestCase):
    def test_the_tools_are_copied_out_of_the_checkout_before_anything_runs(self) -> None:
        run = Bisect()
        run.run()
        self.assertTrue(all(run.files.exists(f"{TOOLS}/{name}") for name in
                            ("convergence-bisect.sh", "convergence_bisect.py", "convergence-bisect-step.sh", "convergence-paths.txt")))

    def test_it_restores_the_fixtures_finds_the_last_green_leg_and_bisects_good_to_bad(self) -> None:
        run = Bisect()
        self.assertEqual(0, run.run())
        self.assertEqual([["git", "checkout", "-q", "--", "test/resources"], [f"{TOOLS}/convergence-bisect.sh", "last-green"],
                          [f"{TOOLS}/convergence-bisect.sh", "bisect", "good456", "bad123"]], [argv for argv, _ in run.calls])
        extra = run.calls[-1][1]
        self.assertEqual({"CONVERGENCE_PATHS_FILE": f"{TOOLS}/convergence-paths.txt", "FIRST_BAD_FILE": f"{TOOLS}/first-bad",
                          "STEP_COMMAND": f"{TOOLS}/convergence-bisect-step.sh"}, dict(extra))

    def test_a_pinned_first_bad_commit_is_an_output(self) -> None:
        run = Bisect(first_bad="cafe789\n")
        run.run()
        self.assertEqual("first-bad=cafe789\n", run.files.read_text("/out"))

    def test_no_pinned_commit_is_no_output(self) -> None:
        for text in (None, ""):
            run = Bisect(first_bad=text)
            run.run()
            self.assertFalse(run.files.exists("/out"))

    def test_no_green_leg_says_so_in_the_summary_and_passes(self) -> None:
        run = Bisect(last_green=(1, ""))
        self.assertEqual(0, run.run())
        self.assertEqual("### Convergence bisect — pl\nNo green pl leg in the last 60 runs — nothing to bisect from.\n",
                         run.files.read_text("/summary"))
        self.assertEqual(2, len(run.calls))

    def test_an_unreadable_run_list_fails_the_step_loudly(self) -> None:
        run = Bisect(last_green=(2, ""))
        self.assertEqual(1, run.run())
        self.assertEqual(["::error::could not read the earlier Convergence runs to find the last green pl leg"], run.said)

    def test_a_failed_bisect_fails_the_step_without_an_output(self) -> None:
        run = Bisect(bisect_status=3, first_bad="cafe\n")
        self.assertEqual(3, run.run())
        self.assertFalse(run.files.exists("/out"))


if __name__ == "__main__":
    unittest.main()
