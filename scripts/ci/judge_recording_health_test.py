"""judge_recording_health.py's cases, on seams that answer from a script and record the outputs."""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Dict, List, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import judge_recording_health as jrh  # noqa: E402

ENV = {"CODE": "pl", "FIXTURE_RELEASE_TAG": "fixtures", "GITHUB_REPOSITORY": "o/r", "GITHUB_RUN_ID": "7",
       "RUNNER_TEMP": "/tmp/r", "GITHUB_STEP_SUMMARY": "/tmp/summary"}


class Script:
    def __init__(self, started: Tuple[int, str] = (0, "2026-11-28T01:00:00Z\n"), present: Tuple[int, str] = (0, "present\n"),
                 verdict: int = 0, manifest: "str | None" = None) -> None:
        self.started, self.present, self.verdict, self.manifest = started, present, verdict, manifest
        self.streamed: List[Sequence[str]] = []
        self.outputs: List[str] = []
        self.log: List[str] = []

    def capture(self, argv: Sequence[str]) -> Tuple[int, str]:
        return self.started if argv[0] == "gh" else self.present

    def stream(self, argv: Sequence[str]) -> int:
        self.streamed.append(argv)
        return self.verdict

    def run(self) -> "Script":
        jrh.judge(ENV, jrh.Seams(self.capture, self.stream, lambda path: self.manifest, self.outputs.append, self.log.append))
        return self


def manifest(**flags: str) -> str:
    return json.dumps({"flags": flags})


class JudgeTest(unittest.TestCase):
    def test_a_healthy_recording_is_judged_against_the_previous_manifest(self) -> None:
        run = Script(manifest=manifest()).run()
        self.assertEqual(["down=", "healthy=true"], run.outputs)
        argv = list(run.streamed[0])
        self.assertEqual(["test/resources/fixtures/enrichment-pl", "--since", "2026-11-28T01:00:00Z", "--previous",
                          "/tmp/r/previous-recording-health-pl.json", "--write", "recording-health-pl.json", "--summary",
                          "/tmp/summary", "--title", "pl"], argv[2:])

    def test_no_previous_manifest_is_judged_against_the_floor_alone(self) -> None:
        run = Script(present=(0, "absent\n"), manifest=manifest()).run()
        self.assertEqual(["no recording-health-pl.json on fixtures yet — judged against the absolute floor alone"], run.log)
        self.assertEqual("healthy=true", run.outputs[-1])

    def test_an_unreadable_start_time_is_unjudged_and_nothing_runs(self) -> None:
        run = Script(started=(1, "")).run()
        self.assertEqual((["healthy=false"], []), (run.outputs, run.streamed))
        self.assertIn("cannot read this run's start time", run.log[0])

    def test_a_failed_manifest_read_is_unjudged(self) -> None:
        run = Script(present=(1, "")).run()
        self.assertEqual((["healthy=false"], []), (run.outputs, run.streamed))
        self.assertIn("cannot read recording-health-pl.json", run.log[0])

    def test_verdict_one_is_unhealthy_without_an_error(self) -> None:
        run = Script(verdict=1, manifest=manifest(**{"a.example": "refused"})).run()
        self.assertEqual((["down=", "healthy=false"], []), (run.outputs, run.log))

    def test_verdict_three_with_the_proxy_unreachable_says_so(self) -> None:
        run = Script(verdict=3, manifest=manifest(a="proxy-unreachable", b="origin-down")).run()
        self.assertEqual(["unknown=proxy-unreachable", "down=b", "healthy=false"], run.outputs)

    def test_verdict_three_otherwise_is_an_origin_down_for_everyone(self) -> None:
        run = Script(verdict=3, manifest=manifest(a="origin-down", b="origin-down")).run()
        self.assertEqual(["unknown=origin-down", "down=a b", "healthy=false"], run.outputs)

    def test_verdict_three_with_an_unreadable_manifest_is_origin_down_with_none_named(self) -> None:
        run = Script(verdict=3).run()
        self.assertEqual(["unknown=origin-down", "down=", "healthy=false"], run.outputs)

    def test_a_verdict_it_does_not_know_is_failed_unjudged_with_an_error(self) -> None:
        run = Script(verdict=2, manifest=manifest()).run()
        self.assertEqual(["down=", "healthy=false"], run.outputs)
        self.assertIn("could not judge pl's recording (2)", run.log[0])


if __name__ == "__main__":
    unittest.main()
