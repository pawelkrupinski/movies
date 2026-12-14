"""detect.py's cases: a fake `run` answers git and matches.sh, so no process starts."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from typing import List, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import detect  # noqa: E402

BASE = "a" * 40


class Fake:
    def __init__(self, missing_base: bool = False, shallow: bool = False, diff: str = "web/a.scala\ndocs/b.md\n", verdict: str = "true\n") -> None:
        self.calls: List[Sequence[str]] = []
        self.stdins: List[str] = []
        self.missing_base, self.shallow, self.diff, self.verdict = missing_base, shallow, diff, verdict

    def __call__(self, argv: Sequence[str], stdin: str) -> str:
        self.calls.append(list(argv))
        self.stdins.append(stdin)
        if argv[1:2] == ["cat-file"] and self.missing_base:
            raise subprocess.CalledProcessError(1, list(argv))
        if argv[1:2] == ["rev-parse"]:
            return "true\n" if self.shallow else "false\n"
        if argv[1:2] == ["diff"]:
            return self.diff
        return self.verdict if argv[0].endswith("matches.sh") else ""


class DetectTest(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.log: List[str] = []

    def env(self, **extra: str) -> dict:
        return {"EVENT": "push", "BASE": BASE, "HEAD": "b" * 40, "PATTERNS": "web/**", "RUNNER_TEMP": self.temp.name,
                "GITHUB_ACTION_PATH": "/action", **extra}

    def test_a_dispatch_counts_everything_as_changed(self) -> None:
        fake = Fake()
        self.assertEqual("true", detect.detect(self.env(EVENT="workflow_dispatch"), fake, self.log.append))
        self.assertEqual([], fake.calls)
        self.assertIn("event=workflow_dispatch", self.log[0])

    def test_a_first_push_or_empty_base_counts_everything_as_changed(self) -> None:
        for base in ("", detect.ZEROS):
            self.assertEqual("true", detect.detect(self.env(BASE=base), Fake(), self.log.append), base)

    def test_a_push_diffs_and_asks_matches_sh(self) -> None:
        fake = Fake(verdict="false\n")
        self.assertEqual("false", detect.detect(self.env(), fake, self.log.append))
        self.assertEqual(["diff", "--name-only", BASE, "b" * 40], fake.calls[1][1:])
        self.assertEqual("/action/matches.sh", fake.calls[2][0])
        self.assertEqual("web/a.scala\ndocs/b.md\n", fake.stdins[2])
        self.assertEqual("web/**\n", open(fake.calls[2][1]).read())
        self.assertEqual(["changed paths:", "  web/a.scala", "  docs/b.md", "matched the filter set: false"], self.log)

    def test_a_missing_base_is_fetched_treeless_and_shallow_into_a_shallow_checkout(self) -> None:
        fake = Fake(missing_base=True, shallow=True)
        detect.detect(self.env(), fake, self.log.append)
        self.assertEqual(["fetch", "--no-tags", "--depth=1", "--filter=blob:none", "origin", BASE], fake.calls[2][1:])

    def test_a_missing_base_never_shallows_a_full_clone(self) -> None:
        fake = Fake(missing_base=True)
        detect.detect(self.env(), fake, self.log.append)
        self.assertEqual(["fetch", "--no-tags", "--filter=blob:none", "origin", BASE], fake.calls[2][1:])

    def test_a_failed_fetch_fails_the_job(self) -> None:
        def failing(argv: Sequence[str], stdin: str) -> str:
            raise subprocess.CalledProcessError(1, list(argv))
        with self.assertRaises(subprocess.CalledProcessError):
            detect.detect(self.env(), failing, self.log.append)


if __name__ == "__main__":
    unittest.main()
