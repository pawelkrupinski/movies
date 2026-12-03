"""run_drift_row.py's cases, on an in-memory disk and scripted processes (the drift check, the seed pickers, harness_aa)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_drift_row as rdr  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"DRIFT_ROW": "takes-drift", "DRIFT_GROUP": "2", "DRIFT_PINS": "7,", "DRIFT_EXPLORE": "", "GITHUB_RUN_ID": "9", "GITHUB_RUN_ATTEMPT": "2",
       "GITHUB_SHA": "headsha", "RUNNER_TEMP": "/tmp/r"}
DRIFT = "/tmp/r/identity-drift"


class Drift:
    def __init__(self, seeds: Tuple[int, str] = (0, "11 12\n"), check: int = 0, judge: int = 0, **env: str) -> None:
        self.env, self.files = {**ENV, **env}, Files.in_memory()
        self.seeds, self.check, self.judge = seeds, check, judge
        self.captured: List[Sequence[str]] = []
        self.streamed: List[Tuple[Sequence[str], Dict[str, str]]] = []
        self.said: List[str] = []

    def run(self, profile: str = "false") -> int:
        def capture(argv: Sequence[str], extra: Mapping[str, str]) -> Tuple[int, str]:
            self.captured.append(argv)
            return self.seeds

        def stream(argv: Sequence[str], extra: Mapping[str, str]) -> int:
            self.streamed.append((argv, dict(extra)))
            return self.judge if "harness_aa.py" in " ".join(argv) else self.check
        return rdr.drift_row(["pl", profile], self.env, self.files, capture, stream, self.said.append)

    def why(self) -> str:
        return self.files.read_text("/tmp/r/leg-verdict-why")


class SeedsTest(unittest.TestCase):
    def test_the_row_asks_drift_seeds_for_its_group_and_pins(self) -> None:
        d = Drift()
        d.run()
        self.assertEqual(["seeds", "--cc", "pl", "--group", "2", "--pins", "7,"], list(d.captured[0][2:]))

    def test_an_aa_pass_replays_the_group_one_seeds(self) -> None:
        d = Drift(DRIFT_ROW="takes-drift-aa-pass-b")
        d.run()
        self.assertEqual("1", d.captured[0][d.captured[0].index("--group") + 1])

    def test_an_exploring_dispatch_picks_random_seeds_with_a_salt_of_its_run(self) -> None:
        d = Drift(DRIFT_EXPLORE="3")
        d.run()
        self.assertEqual(["pick", "--cc", "pl", "--count", "3", "--salt", "9-2-takes-drift"], list(d.captured[0][2:]))

    def test_a_failing_seed_picker_fails_the_step_before_any_replay(self) -> None:
        d = Drift(seeds=(4, ""))
        self.assertEqual((4, []), (d.run(), d.streamed))

    def test_no_seed_is_an_error_and_nothing_is_judged(self) -> None:
        d = Drift(seeds=(0, "\n"))
        self.assertEqual((2, []), (d.run(), d.streamed))
        self.assertIn("::error title=identity drift (pl)::no seed for takes-drift from pins '7,'", d.said[0])


class CheckTest(unittest.TestCase):
    def test_a_green_check_passes_with_its_seeds_in_the_environment(self) -> None:
        d = Drift()
        self.assertEqual(0, d.run())
        argv, extra = d.streamed[0]
        self.assertEqual([os.path.join(rdr.HERE, "identity-drift-check.sh"), "pl", DRIFT], list(argv))
        self.assertEqual({"DRIFT_SEED_LIST": "11 12", "DRIFT_SEED": "11,12"}, extra)
        self.assertEqual(1, len(d.said))
        self.assertFalse(d.files.exists("/tmp/r/leg-verdict-why"))

    def test_a_profiled_dispatch_sources_the_jfr_script_into_the_checks_shell(self) -> None:
        d = Drift()
        d.run(profile="true")
        self.assertEqual(["bash", "-c", '. "$0"; exec "$@"', rdr.JFR, rdr.DRIFT_CHECK, "pl", DRIFT], list(d.streamed[0][0]))

    def test_a_red_check_names_its_seed_verdict_and_reproducer(self) -> None:
        d = Drift(check=1)
        d.files.write_text(f"{DRIFT}/verdict.txt", "2 flips\n")
        d.files.write_text(f"{DRIFT}/reproduce.txt", "IdentityDrift pl --seed 11\n")
        self.assertEqual(1, d.run())
        self.assertEqual("seed 11,12: 2 flips -- reproduce: IdentityDrift pl --seed 11\n", d.why())
        self.assertEqual("::error title=identity drift (pl, seed 11,12)::2 flips -- each named in the step log; "
                         "reproduce: IdentityDrift pl --seed 11", d.said[-1])

    def test_a_red_check_with_no_files_has_defaults(self) -> None:
        d = Drift(check=1)
        d.run()
        self.assertEqual("seed 11,12: divergences, or flips the change adds over its base -- reproduce: "
                         "IdentityDrift pl --seed 11,12\n", d.why())

    def test_a_check_that_could_not_run_says_so_and_keeps_its_status(self) -> None:
        d = Drift(check=137)
        self.assertEqual(137, d.run())
        self.assertEqual("seed 11,12: the drift replay could not run, so nothing was judged\n", d.why())
        self.assertIn("-- see the step log", d.said[-1])

    def test_a_check_that_gave_its_reason_has_it_quoted(self) -> None:
        d = Drift(check=3)
        d.files.write_text(f"{DRIFT}/verdict.txt", "memory guard")
        d.run()
        self.assertEqual("seed 11,12: memory guard\n", d.why())


class HarnessTest(unittest.TestCase):
    def test_an_aa_pass_compares_the_head_with_itself_storing_nothing(self) -> None:
        d = Drift(DRIFT_ROW="takes-drift-aa-pass-a")
        self.assertEqual(0, d.run())
        for _, extra in d.streamed:
            self.assertEqual(("headsha", ""), (extra["DRIFT_BASE"], extra["DRIFT_STORE"]))
        judge = list(d.streamed[1][0])
        self.assertEqual(["judge", "--cc", "pl", "--code", "0", "--verdict", f"{DRIFT}/verdict.txt"], judge[2:])

    def test_the_harness_failing_is_the_steps_and_says_why(self) -> None:
        d = Drift(DRIFT_ROW="takes-drift-aa-pass-a", check=1, judge=1)
        d.files.write_text(f"{DRIFT}/verdict.txt", "passes differ\n")
        self.assertEqual(1, d.run())
        self.assertEqual("harness A/A, seed 11,12: passes differ\n", d.why())

    def test_a_differing_check_is_green_when_the_harness_judges_it_so(self) -> None:
        d = Drift(DRIFT_ROW="takes-drift-aa-pass-a", check=1, judge=0)
        self.assertEqual(0, d.run())
        self.assertFalse(d.files.exists("/tmp/r/leg-verdict-why"))

    def test_a_harness_that_could_not_run_says_so(self) -> None:
        d = Drift(DRIFT_ROW="takes-drift-aa-pass-a", judge=2)
        d.run()
        self.assertEqual("harness A/A, seed 11,12: could not run\n", d.why())


if __name__ == "__main__":
    unittest.main()
