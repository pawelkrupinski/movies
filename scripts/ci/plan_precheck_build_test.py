"""plan_precheck_build.py's cases, on a fake process table and an in-memory disk."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import plan_precheck_build as ppb  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"EVENT": "workflow_run", "PATTERNS": "web/src/**\nbuild.sbt\n", "GITHUB_REPOSITORY": "o/r", "RUNNER_TEMP": "/tmp/r"}


class Processes:
    """Answers by the command's first word and second word; records every call."""

    def __init__(self, answers: Dict[str, Tuple[int, str]]) -> None:
        self.answers = answers
        self.calls: List[Tuple[List[str], str]] = []

    def __call__(self, argv: Sequence[str], stdin: str) -> Tuple[int, str]:
        self.calls.append((list(argv), stdin))
        key = argv[0] if argv[0] != "git" else f"git {argv[1]}"
        return self.answers.get(key if not argv[0].endswith("matches.sh") else "matches", (0, ""))


class DecideTest(unittest.TestCase):
    def decide(self, run: Processes, **env: str):
        said: List[str] = []
        files = Files.in_memory()
        return ppb.decide({**ENV, **env}, run, files, said.append), said, files

    def test_a_dispatch_builds_without_asking_github(self) -> None:
        run = Processes({})
        verdict, said, _ = self.decide(run, EVENT="workflow_dispatch")
        self.assertEqual(("true", [], ["workflow_dispatch: a build was asked for"]), (verdict, run.calls, said))

    def test_no_earlier_successful_run_builds(self) -> None:
        verdict, said, _ = self.decide(Processes({"gh": (0, "\n")}))
        self.assertEqual(("true", ["no earlier successful run: building"]), (verdict, said))

    def test_an_unreachable_base_builds_after_trying_to_fetch_it(self) -> None:
        run = Processes({"gh": (0, "abc\n"), "git cat-file": (1, ""), "git fetch": (1, "")})
        verdict, said, _ = self.decide(run)
        self.assertEqual(("true", ["base abc unreachable: building"]), (verdict, said))
        self.assertEqual(["gh", "git", "git", "git"], [argv[0] for argv, _ in run.calls])

    def test_the_base_is_fetched_with_depth_only_into_a_shallow_checkout(self) -> None:
        for shallow, flags in (("true\n", ["--depth=1"]), ("false\n", [])):
            run = Processes({"gh": (0, "abc\n"), "git cat-file": (1, ""), "git rev-parse": (0, shallow), "git fetch": (1, "")})
            self.decide(run)
            self.assertEqual(["git", "fetch", "--no-tags", *flags, "--filter=blob:none", "origin", "abc"], run.calls[-1][0])

    def test_a_base_fetched_when_missing_is_compared(self) -> None:
        run = Processes({"gh": (0, "abc\n"), "git cat-file": (1, ""), "git fetch": (0, ""),
                         "git diff": (0, "docs/a.md\n"), "matches": (0, "false\n")})
        verdict, _, _ = self.decide(run)
        self.assertEqual("false", verdict)

    def test_the_changed_paths_are_matched_against_the_patterns(self) -> None:
        run = Processes({"gh": (0, "abc\n"), "git diff": (0, "web/src/A.scala\n"), "matches": (0, "true\n")})
        verdict, said, files = self.decide(run)
        self.assertEqual("true", verdict)
        self.assertEqual("web/src/**\nbuild.sbt\n", files.read_text("/tmp/r/precheck-patterns"))
        matches = run.calls[-1]
        self.assertEqual((["/tmp/r/precheck-patterns"], "web/src/A.scala\n"), (matches[0][1:], matches[1]))
        self.assertEqual(["changed since abc:", "  web/src/A.scala", "sbt's inputs changed: true"], said)

    def test_a_failing_gh_fails_the_step(self) -> None:
        with self.assertRaises(SystemExit):
            self.decide(Processes({"gh": (1, "")}))


if __name__ == "__main__":
    unittest.main()
