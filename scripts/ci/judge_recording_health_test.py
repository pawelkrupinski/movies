"""judge_recording_health.py's cases: on seams that answer from a script and record the outputs, and the whole step over a
tree that holds an earlier recording's refusals."""
from __future__ import annotations

import gzip
import json
import os
import sys
import unittest
from typing import List, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import judge_recording_health as jrh  # noqa: E402
from harness import cli_harness  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"CODE": "pl", "FIXTURE_RELEASE_TAG": "fixtures", "RUNNER_TEMP": "/tmp/r",
       "GITHUB_STEP_SUMMARY": "/tmp/summary"}
RUN_CREATED = 1_797_353_773   # 2026-12-15T16:56:13Z, Record scrape fixtures #267
LEG_STARTED = RUN_CREATED + 23_061   # its germany leg, after its wait in the queue


class Script:
    def __init__(self, since: "float | None" = 1795827600.0, present: Tuple[int, str] = (0, "present\n"),
                 verdict: int = 0, manifest: "str | None" = None) -> None:
        self.since, self.present, self.verdict, self.manifest = since, present, verdict, manifest
        self.streamed: List[Sequence[str]] = []
        self.outputs: List[str] = []
        self.log: List[str] = []

    def capture(self, argv: Sequence[str]) -> Tuple[int, str]:
        return self.present

    def stream(self, argv: Sequence[str]) -> int:
        self.streamed.append(argv)
        return self.verdict

    def run(self) -> "Script":
        jrh.judge(ENV, self.since, jrh.Seams(self.capture, self.stream, lambda path: self.manifest,
                                             self.outputs.append, self.log.append))
        return self


def manifest(**flags: str) -> str:
    return json.dumps({"flags": flags})


class JudgeTest(unittest.TestCase):
    def test_a_healthy_recording_is_judged_against_the_previous_manifest(self) -> None:
        run = Script(manifest=manifest()).run()
        self.assertEqual(["down=", "healthy=true"], run.outputs)
        argv = list(run.streamed[0])
        self.assertEqual(["test/resources/fixtures/enrichment-pl", "--since", "1795827600.0", "--previous",
                          "/tmp/r/previous-recording-health-pl.json", "--write", "recording-health-pl.json", "--summary",
                          "/tmp/summary", "--title", "pl"], argv[2:])

    def test_no_previous_manifest_is_judged_against_the_floor_alone(self) -> None:
        run = Script(present=(0, "absent\n"), manifest=manifest()).run()
        self.assertEqual(["no recording-health-pl.json on fixtures yet — judged against the absolute floor alone"], run.log)
        self.assertEqual("healthy=true", run.outputs[-1])

    def test_a_leg_whose_start_nothing_marks_is_unjudged_and_nothing_runs(self) -> None:
        run = Script(since=None).run()
        self.assertEqual((["healthy=false"], []), (run.outputs, run.streamed))
        self.assertIn("no tree-restore.started says when this leg started", run.log[0])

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

    def test_the_leg_starts_when_setup_starts_fetching_the_tree(self) -> None:
        files = Files.in_memory(now=lambda: 7.0)
        self.assertIsNone(jrh.leg_start(files, "/runner"))
        files.write_bytes("/runner/tree-restore.started", b"")
        self.assertEqual(7.0, jrh.leg_start(files, "/runner"))


class WholeStepTest(cli_harness.ToolCase):
    """The step over a real tree, with a gh that knows when the run was created and holds no previous manifest."""

    def outputs_after_refusals_at(self, refused_at: int) -> str:
        self.fakes.script("gh", 'case "$1" in api) echo 2026-12-15T16:56:13Z ;; '
                                '*) echo "no assets match the file pattern" >&2; exit 1 ;; esac')
        self.write("test/resources/fixtures/enrichment-de/api.themoviedb.org/3/movie/1", "{}")
        for n in range(40):
            self.refusal(n, refused_at)
        os.utime(self.write("runner/tree-restore.started", ""), (LEG_STARTED, LEG_STARTED))
        self.run_tool(os.path.join(HERE, "judge_recording_health.py"), tool="python3",
                      env={"CODE": "de", "FIXTURE_RELEASE_TAG": "fixtures", "GITHUB_REPOSITORY": "o/r", "GITHUB_RUN_ID": "7",
                           "RUNNER_TEMP": self.path("runner"), "GITHUB_OUTPUT": self.path("outputs"),
                           "GITHUB_STEP_SUMMARY": self.path("summary")})
        return self.read("outputs")

    def refusal(self, n: int, at: int) -> None:
        entry = self.write(f"test/resources/fixtures/enrichment-de/.enrichment-cache/{n}.entry", "")
        with open(entry, "wb") as f:
            f.write(gzip.compress(f"GET https://letterboxd.com/tmdb/{n}/\nfailed\n{at * 1000}\n403\nGET\nHTTP 403".encode()))

    def test_refusals_an_earlier_recording_met_while_this_run_was_queued_are_not_its_own(self) -> None:
        self.assertIn("healthy=true", self.outputs_after_refusals_at(LEG_STARTED - 7200))

    def test_refusals_this_leg_met_fail_it(self) -> None:
        self.assertIn("healthy=false", self.outputs_after_refusals_at(LEG_STARTED + 60))


if __name__ == "__main__":
    unittest.main()
