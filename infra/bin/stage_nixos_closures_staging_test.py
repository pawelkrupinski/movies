#!/usr/bin/env python3
"""stage-nixos-closures's staging over a scripted runner and a manual clock: the commands it starts, the one retry it
makes (a fetcher-cache race, and only that), who it connects as, and the steps of a host's stage."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest
from typing import Callable, List, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
from seams.tool_clock import ManualClock  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

_loader = importlib.machinery.SourceFileLoader("stage_nixos_closures", os.path.join(HERE, "stage-nixos-closures"))
_spec = importlib.util.spec_from_loader(_loader.name, _loader)
assert _spec is not None
stage = importlib.util.module_from_spec(_spec)
_loader.exec_module(stage)

RACE = "error: opening Git repository tarball-cache"


class Scripted(RecordingRunner):
    """Answers each captured command from `answer(argv)`."""

    def __init__(self, answer: Callable[[List[str]], Captured]) -> None:
        super().__init__()
        self.answer = answer

    def captured(self, command: Command) -> Captured:
        return self.answer(list(command.argv))

    @property
    def argvs(self) -> List[List[str]]:
        return [list(c.argv) for c in self.commands]


def staging(answer: Callable[[List[str]], Captured], ssh_user: Optional[str] = None, key: str = ""):
    runner, clock = Scripted(answer), ManualClock()
    return stage.Staging(stage.Process(runner, {"PATH": "/bin"}), clock, ssh_user, key), runner, clock


class RunTest(unittest.TestCase):
    def test_commands_run_in_the_repository_with_the_environment(self) -> None:
        runner = Scripted(lambda argv: Captured(0, " out \n", ""))
        stage.Process(runner, {"PATH": "/bin"}).once(["nix", "x"])
        self.assertEqual((stage.REPO, {"PATH": "/bin"}), (runner.commands[0].cwd, dict(runner.commands[0].env)))

    def test_a_fetch_cache_race_is_retried_after_each_delay_and_then_answers(self) -> None:
        answers = iter([Captured(1, "", RACE), Captured(1, "", RACE), Captured(0, "fine\n", "")])
        s, runner, clock = staging(lambda argv: next(answers))
        self.assertEqual(("fine", None), s.run(["nix", "eval"]))
        self.assertEqual((3, list(stage.FETCH_CACHE_RETRY_DELAYS)), (len(runner.commands), clock.slept))

    def test_any_other_failure_is_an_answer_at_once_with_its_last_line(self) -> None:
        s, runner, _ = staging(lambda argv: Captured(1, "", "first\nlast line\n"))
        self.assertEqual((None, "last line"), s.run(["nix", "build"]))
        self.assertEqual(1, len(runner.commands))

    def test_a_failure_with_no_words_says_its_exit_status(self) -> None:
        self.assertEqual((None, "exit 7"), staging(lambda argv: Captured(7, "", ""))[0].run(["x"]))


class TargetsTest(unittest.TestCase):
    def test_the_staging_account_by_default_and_ssh_user_when_set(self) -> None:
        self.assertEqual("nixdeploy@h", staging(lambda a: Captured(0, "", ""))[0].target("h"))
        self.assertEqual("me@h", staging(lambda a: Captured(0, "", ""), ssh_user=" me ")[0].target("h"))
        self.assertEqual("h", staging(lambda a: Captured(0, "", ""), ssh_user="")[0].target("h"))

    def test_a_person_activates_as_a_login_never_nixdeploy(self) -> None:
        self.assertEqual(("me@h", "<your-login>@h"), (stage.admin_target("me", "h"), stage.admin_target("", "h")))

    def test_signing_needs_a_key_and_without_one_starts_nothing(self) -> None:
        s, runner, _ = staging(lambda a: Captured(0, "", ""))
        self.assertEqual((None, []), (s.sign("/nix/store/x"), runner.argvs))
        s, runner, _ = staging(lambda a: Captured(0, "", ""), key="/k")
        s.sign("/nix/store/x")
        self.assertEqual([["nix", "store", "sign", "--key-file", "/k", "--recursive", "/nix/store/x"]], runner.argvs)


class StageTest(unittest.TestCase):
    @staticmethod
    def answers(running: str, fail: str = "") -> Callable[[List[str]], Captured]:
        def answer(argv: List[str]) -> Captured:
            if fail and fail in " ".join(argv):
                return Captured(1, "", "boom")
            if argv[:3] == ["nix", "eval", "--raw"]:
                return Captured(0, "1.2.3.4", "")
            if argv[:2] == ["nix", "build"]:
                return Captured(0, "/nix/store/new\n", "")
            if argv[0] == "ssh" and argv[-1] == "current":
                return Captured(0, running, "")
            return Captured(0, "", "")
        return answer

    def test_a_host_is_evaluated_built_checked_copied_and_pinned_in_that_order(self) -> None:
        s, runner, _ = staging(self.answers("/nix/store/old"))
        name, address, state, detail, timings = s.stage("mongo-1")
        self.assertEqual(("mongo-1", "1.2.3.4", "staged", "/nix/store/new"), (name, address, state, detail))
        self.assertEqual(["eval", "build", "check-current", "sign", "copy", "pin"], list(timings))
        self.assertEqual(["nix eval", "nix build", "ssh", "nix copy", "ssh"],
                         [" ".join(a[:2]) if a[0] == "nix" else "ssh" for a in runner.argvs])
        self.assertIn(["ssh", *stage.SSH_OPTIONS, "nixdeploy@1.2.3.4", "pin /nix/store/new"], runner.argvs)

    def test_a_host_already_running_the_closure_is_current(self) -> None:
        self.assertEqual("already running", staging(self.answers("/nix/store/new"))[0].stage("h")[2])

    def test_a_failing_step_ends_the_host_with_its_state(self) -> None:
        self.assertEqual(("build failed", "boom"), staging(self.answers("", fail="nix build"))[0].stage("h")[2:4])
        self.assertEqual(("copy failed", "boom"), staging(self.answers("", fail="nix copy"))[0].stage("h")[2:4])


if __name__ == "__main__":
    unittest.main()
