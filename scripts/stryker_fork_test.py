#!/usr/bin/env python3
"""The local mutation runners use the stryker4s fork CI uses, from the one place both read (.github/stryker4s-fork/).
Local and CI lay in the same two files at the same targets, so their versions cannot differ; nothing else in the tools or
workflows pins a fork version; a local run lays the fork in for its sbt call and puts the build's files back; without
STRYKER4S_PACKAGES_TOKEN it exits 2 and never runs sbt (no silent fallback to upstream).
Run: python3 scripts/stryker_fork_test.py"""
from __future__ import annotations

import contextlib
import io
import os
import re
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import code_reports  # noqa: E402
import mutation_check as stryker_fork  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402

TOOLS = code_reports.TOOLS
REAL = Files(LocalDisk(), TOOLS)
WORKFLOWS = (".github/workflows/code-reports.yml", ".github/workflows/mutation-changed.yml")


class Observing(RecordingRunner):
    """Records the fork files the build held while each sbt call ran."""

    def __init__(self, files: Files) -> None:
        super().__init__()
        self.files, self.seen = files, []  # type: Files, List[str]

    def ran(self, command: Command) -> int:
        if code_reports.CLEAR not in command.argv:
            self.seen.append(self.files.read_text("project/stryker4s.sbt"))
        return 1  # no report: the run ends, which is all these cases need


def in_memory() -> Files:
    files = Files.in_memory()
    for source, _ in stryker_fork.LAID:
        files.write_text(os.path.join(stryker_fork.FORK_DIR, source), REAL.read_text(os.path.join(stryker_fork.FORK_DIR, source)))
    files.write_text("project/stryker4s.sbt", 'addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s" % "1.1.2")\n')
    return files


class ForkVersionTest(unittest.TestCase):
    def test_local_and_ci_lay_in_the_same_files_at_the_same_targets_so_their_versions_cannot_differ(self) -> None:
        for workflow in WORKFLOWS:
            text = REAL.read_text(workflow)
            for source, target in stryker_fork.LAID:
                self.assertIn(f"cp {stryker_fork.FORK_DIR}/{source} {target}", text, f"{workflow} lays {source} elsewhere")
        wanted = stryker_fork.fork_version(REAL, TOOLS)
        self.assertRegex(wanted, r"^\d+\.\d+\.\d+-bitcashier\.\d+$")
        files = in_memory()
        with stryker_fork.fork_laid(files, files.path(""), files.path("")):
            self.assertEqual(stryker_fork.FORK_VERSION.search(files.read_text("project/stryker4s.sbt")).group(1), wanted)  # type: ignore[union-attr]
            self.assertEqual(files.read_text("stryker4s-fork.sbt"), REAL.read_text(".github/stryker4s-fork/resolvers.sbt"))

    def test_no_script_or_workflow_pins_a_second_fork_version(self) -> None:
        pin = re.compile(r'"sbt-stryker4s"\s*%+\s*"[^"]*bitcashier|sbt-stryker4s[ :@=]+\d+\.\d+\.\d+-bitcashier')
        sources = [os.path.join("scripts", n) for n in REAL.list("scripts") if n.endswith((".py", ".sh"))] + list(WORKFLOWS)
        sources += [os.path.join("project", n) for n in REAL.list("project", ".sbt")]
        for path in sources:
            if path != "scripts/stryker_fork_test.py":
                self.assertIsNone(pin.search(REAL.read_text(path)), f"{path} pins the fork's version: read plugins.sbt")

    def test_the_build_s_own_files_come_back_after_the_run(self) -> None:
        files = in_memory()
        before = files.read_text("project/stryker4s.sbt")
        with stryker_fork.fork_laid(files, files.path(""), files.path("")):
            self.assertNotEqual(files.read_text("project/stryker4s.sbt"), before)
        self.assertEqual(files.read_text("project/stryker4s.sbt"), before)
        self.assertFalse(files.exists("stryker4s-fork.sbt"))


class LocalRunTest(unittest.TestCase):
    def run_report(self, env: dict, *argv: str):  # type: ignore[no-untyped-def]
        files = in_memory()
        runner = Observing(files)
        err = io.StringIO()
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(err):
            code = code_reports.main(["mutation", "base", "--log", "/log", *argv], files, runner, env)
        return code, runner, err.getvalue(), files

    def test_a_local_run_runs_under_the_fork_and_leaves_the_build_as_it_was(self) -> None:
        code, runner, _, files = self.run_report({stryker_fork.TOKEN: "x"})
        self.assertEqual(code, 1)
        self.assertEqual(len(runner.seen), 1)
        self.assertIn(stryker_fork.fork_version(REAL, TOOLS), runner.seen[0])
        self.assertIn('"sbt-stryker4s" % "1.1.2"', files.read_text("project/stryker4s.sbt"))
        self.assertFalse(files.exists("stryker4s-fork.sbt"))

    def test_no_token_exits_2_names_the_vault_command_and_never_runs_sbt(self) -> None:
        code, runner, err, _ = self.run_report({})
        self.assertEqual(code, 2)
        self.assertEqual(runner.commands, [])
        self.assertIn("secrets run movies STRYKER4S_PACKAGES_TOKEN --", err)

    def test_ci_passes_its_own_sbt_and_lays_the_fork_in_itself(self) -> None:
        code, runner, _, _ = self.run_report({}, "--sbt", "sbt")
        self.assertEqual(code, 1)  # the stub run fails, but it ran: no token check, no lay-in by the tool
        self.assertEqual(runner.seen, ['addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s" % "1.1.2")\n'])


if __name__ == "__main__":
    unittest.main()
