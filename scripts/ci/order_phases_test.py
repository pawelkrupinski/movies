#!/usr/bin/env python3
"""scripts/ci/order_phases.py against a scripted `gh` runner and in-memory files, in-process, so no case depends on
how fast a process starts: `one` only for a known change off main touching no order path; `both` on main and on every
failure, ambiguity or order path -- it never drops a row it cannot prove it may. One case stays black-box
(cli_harness, a real `gh` stub that never answers): the bound's real cut-off, which a slow machine cannot turn into
an answer. Run: python3 scripts/ci/order_phases_test.py"""
from __future__ import annotations

import io
import os
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import order_phases  # noqa: E402
import tool_process  # noqa: E402
from harness import cli_harness  # noqa: E402
from seams import tool_files  # noqa: E402
from vcs import tool_github  # noqa: E402

PATHS_FILE = "/work/order-paths.txt"
ORDER_PATHS = "# what can make the films depend on arrival order\ncommon/src/main/\nworker/src/main/\nscrapers/src/main/\n" \
              "identity/src/main/\ne2e/src/test/scala/services/movies/\nbuild.sbt\nproject/\n.github/workflows/\n" \
              ".github/order-independence-paths.txt\nscripts/ci/order-phases.sh\nscripts/ci/order_phases.py\n"
ORDER_FILES = [
    "common/src/main/x", "worker/src/main/x", "scrapers/src/main/x",
    "e2e/src/test/scala/services/movies/GermanyConvergenceSpec.scala", "build.sbt", "project/plugins.sbt",
    ".github/workflows/country-convergence-leg.yml", ".github/order-independence-paths.txt",
    "scripts/ci/order-phases.sh", "scripts/ci/order_phases.py",
]


class ScriptedGh:
    """The `gh` runner as the tool meets it: the changed files one a line, or a failed read (exit 1), no file list
    (exit 5, what gh's --jq exits when the tool's filter fires) or a read cut off by its bound (exit 124)."""

    def __init__(self, files: str = "", outcome: str = "") -> None:
        self.files, self.outcome = files, outcome
        self.asked: List[List[str]] = []

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.asked.append(list(command.argv))
        codes = {"fail": (1, "HTTP 502"), "nolist": (5, ""), "hang": (tool_process.TIMED_OUT, "")}
        code, err = codes.get(self.outcome, (0, ""))
        return tool_process.Captured(code, "" if code else "".join(f"{n}\n" for n in self.files.split("\n") if n), err)

    def run(self, command: tool_process.Command) -> int:
        return self.capture(command).code


class Phases:
    def __init__(self, stdout: str, stderr: str, code: int, gh: ScriptedGh) -> None:
        self.stdout, self.stderr, self.code, self.gh = stdout, stderr, code, gh


def phases(ref: str, sha: str, files: str = "", gh: str = "", repo: str = "o/r",
           paths: Optional[str] = ORDER_PATHS) -> Phases:
    disk = tool_files.Files.in_memory()
    if paths is not None:
        disk.write_text(PATHS_FILE, paths)
    runner = ScriptedGh(files, gh)
    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        code = order_phases.main([ref, sha], {"GH_REPO": repo, "ORDER_PATHS": PATHS_FILE}, disk,
                                 tool_github.GitHub(runner, {}, disk))
    return Phases(out.getvalue(), err.getvalue(), code, runner)


class OrderPhasesTest(unittest.TestCase):
    def assertPhases(self, expected: str, done: Phases) -> None:
        self.assertEqual(0, done.code, done.stderr)
        self.assertEqual(expected + "\n", done.stdout, done.stderr)

    def test_main_runs_both_whatever_changed_without_asking(self) -> None:
        done = phases("refs/heads/main", "abc", "README.md")
        self.assertPhases("both", done)
        self.assertEqual([], done.gh.asked)

    def test_a_branch_changing_only_docs_and_scripts_runs_one_comparing_its_commit_with_main(self) -> None:
        done = phases("refs/heads/agent", "abc", "docs/x.md\nscripts/identity-measure")
        self.assertPhases("one", done)
        self.assertEqual(["api", "repos/o/r/compare/main...abc"], done.gh.asked[0][1:3])

    def test_a_branch_touching_the_resolver_runs_both_saying_which_file(self) -> None:
        done = phases("refs/heads/agent", "abc", "docs/x.md\nidentity/src/main/scala/A.scala")
        self.assertPhases("both", done)
        self.assertIn("identity/src/main/scala/A.scala is order code", done.stderr)

    def test_a_branch_touching_any_order_path_runs_both(self) -> None:
        for path in ORDER_FILES:
            with self.subTest(path):
                self.assertPhases("both", phases("refs/heads/agent", "abc", path))

    def test_a_change_that_cannot_be_read_runs_both(self) -> None:
        self.assertPhases("both", phases("refs/heads/agent", "abc", gh="fail"))

    def test_a_read_cut_off_by_its_bound_runs_both(self) -> None:
        done = phases("refs/heads/agent", "abc", gh="hang")
        self.assertPhases("both", done)
        self.assertIn("could not read the change from main", done.stderr)

    def test_an_answer_with_no_file_list_runs_both(self) -> None:
        self.assertPhases("both", phases("refs/heads/agent", "abc", gh="nolist"))

    def test_a_list_that_may_be_cut_short_runs_both_and_one_below_it_runs_one(self) -> None:
        names = lambda n: "\n".join(f"docs/{i}.md" for i in range(1, n + 1))  # noqa: E731
        self.assertPhases("both", phases("refs/heads/agent", "abc", names(100)))
        self.assertPhases("one", phases("refs/heads/agent", "abc", names(99)))

    def test_no_commit_or_no_repository_runs_both(self) -> None:
        self.assertPhases("both", phases("refs/heads/agent", ""))
        self.assertPhases("both", phases("refs/heads/agent", "abc", repo=""))

    def test_an_unreadable_path_list_runs_both(self) -> None:
        self.assertPhases("both", phases("refs/heads/agent", "abc", "docs/x.md", paths=None))

    def test_a_branch_identical_to_main_runs_one(self) -> None:
        self.assertPhases("one", phases("refs/heads/agent", "abc", ""))


class OrderPhasesProcessTest(cli_harness.ToolCase):
    """The one real process: a `gh` that never answers is killed at the bound. Deterministic -- the stub sleeps a
    day, so no load can make it answer; the bound only has to be reached."""
    TOOL = cli_harness.tool_path("scripts/ci/order_phases.py", "scripts/ci/order-phases.sh")

    def test_a_read_that_hangs_is_cut_off_and_runs_both(self) -> None:
        self.fakes.script("gh", "exec sleep 86400\n")
        done = self.run_tool("refs/heads/agent", "abc", env={"GH_REPO": "o/r", "ORDER_PHASES_TIMEOUT": "2",
                                                              "ORDER_PATHS": None})
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("both\n", done.stdout, done.stderr)


if __name__ == "__main__":
    unittest.main()
