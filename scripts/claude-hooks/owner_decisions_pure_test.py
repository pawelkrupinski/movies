#!/usr/bin/env python3
"""scripts/claude-hooks/owner-decisions and root-checkout-guard: their pure decisions, loaded as modules (the tools have no .py)."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import json
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))


def load(name: str) -> ModuleType:
    loader = importlib.machinery.SourceFileLoader(name.replace("-", "_"), os.path.join(HERE, name))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402

decisions = load("owner-decisions")
guard = load("root-checkout-guard")
GROUND = decisions.Ground(6.0, {}, "/w")
ASK = {"block": "b1", "q": "Q?", "how": "! decide", "keys": ["k"]}


class UnseenAsksTest(unittest.TestCase):
    def test_a_new_ask_is_shown_and_stamped(self) -> None:
        state, shown = decisions.unseen_asks([ASK], {}, 100.0)
        self.assertEqual(([ASK], 100.0), (shown, state["b1"]["at"]))

    def test_an_ask_shown_a_moment_ago_with_the_same_question_is_left_out_and_the_state_unchanged(self) -> None:
        state0 = decisions.unseen_asks([ASK], {}, 100.0)[0]
        state, shown = decisions.unseen_asks([ASK], state0, 101.0)
        self.assertEqual(([], state0), (shown, state))

    def test_a_changed_question_or_a_lapsed_reminder_shows_it_again_and_the_input_state_is_not_mutated(self) -> None:
        state0 = decisions.unseen_asks([ASK], {}, 100.0)[0]
        self.assertEqual([dict(ASK, q="Q2?")], decisions.unseen_asks([dict(ASK, q="Q2?")], state0, 101.0)[1])
        self.assertEqual([ASK], decisions.unseen_asks([ASK], state0, 100.0 + decisions.REMIND_SECONDS + 1)[1])
        self.assertEqual(100.0, state0["b1"]["at"])


class WhatChangedTest(unittest.TestCase):
    BEFORE = {"branch": "main", "status": [" M a"]}

    def test_nothing_new_says_nothing(self) -> None:
        self.assertEqual([], guard.what_changed(self.BEFORE, "main", {" M a"}, "/r"))

    def test_a_switched_branch_and_new_dirty_paths_are_each_named(self) -> None:
        lines = guard.what_changed(self.BEFORE, "feat", {" M a", "?? b"}, "/r")
        self.assertEqual("switched the ROOT checkout's branch from main to feat -- switch it back", lines[0])
        self.assertEqual(["left these paths dirty in the ROOT checkout (/r):", "  ?? b"], lines[1:3])

    def test_more_than_twenty_new_paths_are_cut_with_a_count(self) -> None:
        lines = guard.what_changed(self.BEFORE, "main", {"?? %02d" % i for i in range(25)}, "/r")
        self.assertIn("  ... and 5 more", lines)


class SessionReactionTest(unittest.TestCase):
    def test_a_compaction_or_clear_forgets_and_announces_without_asking_where(self) -> None:
        def never() -> bool:
            raise AssertionError("asked")

        for source in ("compact", "clear"):
            self.assertEqual((True, True), decisions.session_reaction(source, never))

    def test_startup_and_resume_announce_only_in_the_root_checkout(self) -> None:
        for source in ("startup", "resume"):
            self.assertEqual((False, True), decisions.session_reaction(source, lambda: True))
            self.assertEqual((False, False), decisions.session_reaction(source, lambda: False))

    def test_any_other_source_says_nothing_and_never_asks(self) -> None:
        def never() -> bool:
            raise AssertionError("asked")

        self.assertEqual((False, False), decisions.session_reaction("other", never))


class ScriptedGit:
    """A Runner answering each `git rev-parse <flag>` from `answers` (a flag missing from it fails)."""

    def __init__(self, answers: dict[str, str]) -> None:
        self.answers, self.commands = answers, []

    def capture(self, command: Command) -> Captured:
        self.commands.append(command)
        answer = self.answers.get(command.argv[-1])
        return Captured(0, answer + "\n", "") if answer is not None else Captured(128, "", "fatal")


class StateOnInMemoryDisk(unittest.TestCase):
    """The hook's session state and agentctl's snapshot, read and written through Files (no real disk)."""

    def setUp(self) -> None:
        self.files = Files.in_memory(now=decisions.machine.wall)
        self.state_dir = decisions.STATE_DIR

    def test_a_saved_state_is_loaded_back_and_a_missing_or_garbled_one_is_empty(self) -> None:
        self.assertEqual({}, decisions.load_state(self.files, "s1"))
        decisions.save_state(self.files, "s1", {"b1": {"at": 1.0}}, decisions.machine.wall())
        self.assertEqual({"b1": {"at": 1.0}}, decisions.load_state(self.files, "s1"))
        self.files.write_text(decisions.state_path("s2"), "{not json")
        self.assertEqual({}, decisions.load_state(self.files, "s2"))

    def test_saving_sweeps_the_states_a_week_old_and_keeps_the_rest(self) -> None:
        clock = [decisions.machine.wall() - decisions.STATE_TTL_SECONDS - 10]
        disk = Files.in_memory(now=lambda: clock[0])
        disk.write_text(decisions.state_path("old"), "{}")
        clock[0] = decisions.machine.wall()
        decisions.save_state(disk, "new", {}, decisions.machine.wall())
        self.assertFalse(disk.exists(decisions.state_path("old")))
        self.assertTrue(disk.exists(decisions.state_path("new")))

    def test_a_snapshot_is_read_through_files_and_an_unreadable_one_is_none(self) -> None:
        path = decisions.snapshot_path(GROUND.env)
        self.assertIsNone(decisions.read_snapshot(self.files, path))
        self.files.write_text(path, json.dumps({"tick_at": 5, "asks": [ASK]}))
        self.assertEqual([ASK], decisions.pending_decisions(self.files, GROUND))
        self.files.write_text(path, "garbage")
        self.assertEqual([], decisions.pending_decisions(self.files, GROUND))

    def test_session_start_after_a_clear_forgets_the_sessions_state_through_files(self) -> None:
        decisions.save_state(self.files, "s1", {"b1": {}}, GROUND.now)
        decisions.session_start({"session_id": "s1", "source": "clear"}, self.files, ScriptedGit({}), GROUND)
        self.assertFalse(self.files.exists(decisions.state_path("s1")))

    def test_the_root_checkout_is_asked_of_the_runner_with_the_hooks_bound_and_lock_free_environment(self) -> None:
        runner = ScriptedGit({"--git-dir": "/r/.git", "--git-common-dir": "/r/.git"})
        self.assertTrue(decisions.in_root_checkout(decisions.Git(runner, {}), "/r"))
        self.assertEqual({5}, {c.timeout for c in runner.commands})
        self.assertEqual({"0"}, {c.env["GIT_OPTIONAL_LOCKS"] for c in runner.commands})
        self.assertFalse(decisions.in_root_checkout(decisions.Git(ScriptedGit({"--git-dir": "/r/.git/worktrees/w", "--git-common-dir": "/r/.git"}), {}), "/r"))
        self.assertFalse(decisions.in_root_checkout(decisions.Git(ScriptedGit({}), {}), "/nowhere"))


class GitByArguments:
    """A Runner answering a `git -C <dir> <args>` by its arguments after the directory (an unknown one fails)."""

    def __init__(self, answers: dict[str, str]) -> None:
        self.answers, self.commands = dict(answers), []

    def capture(self, command: Command) -> Captured:
        self.commands.append(command)
        answer = self.answers.get(" ".join(command.argv[3:]))
        return Captured(0, answer, "") if answer is not None else Captured(128, "", "fatal")


ROOT_GIT = {"rev-parse --path-format=absolute --git-common-dir": "/r/.git\n", "worktree list --porcelain": "worktree /r\n",
            "rev-parse --show-toplevel": "/r\n", "symbolic-ref -q --short HEAD": "main\n",
            "status --porcelain --untracked-files=all": " M a\n"}


def host(runner: GitByArguments) -> "guard.Host":
    return guard.Host(runner, {}, "/r", "/tmp")


class RootCheckoutGuardOnInMemoryDisk(unittest.TestCase):
    """The guard's git (a Runner) and its one-call state file (Files), no real git and no real disk."""

    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.event = {"session_id": "s", "tool_use_id": "t1", "cwd": "/r", "tool_input": {"command": "ls"}}
        self.files.make_directories("/r")

    def test_git_is_run_by_the_runner_in_the_asked_directory_lock_free_and_bounded(self) -> None:
        runner = GitByArguments(ROOT_GIT)
        self.assertEqual((0, "/r\n"), host(runner).git("/r", "rev-parse", "--show-toplevel"))
        command = runner.commands[0]
        self.assertEqual((["-C", "/r", "rev-parse", "--show-toplevel"], 20, "0"),
                         (list(command.argv[1:]), command.timeout, command.env["GIT_OPTIONAL_LOCKS"]))

    def test_the_pre_hook_leaves_the_roots_state_for_the_post_hook_which_names_a_new_dirty_path_and_removes_it(self) -> None:
        pre = GitByArguments(ROOT_GIT)
        self.assertEqual(0, guard.guard_bash_pre(self.event, "/r", host(pre), self.files))
        self.assertTrue(self.files.exists(guard.state_file(self.files, self.event, "/tmp")))
        post = GitByArguments(dict(ROOT_GIT, **{"status --porcelain --untracked-files=all": " M a\n?? b\n"}))
        self.assertEqual(2, guard.guard_bash_post(self.event, "/r", host(post), self.files))
        self.assertFalse(self.files.exists(guard.state_file(self.files, self.event, "/tmp")))

    def test_a_post_hook_with_no_state_is_silent(self) -> None:
        self.assertEqual(0, guard.guard_bash_post(self.event, "/r", host(GitByArguments(ROOT_GIT)), self.files))

    def test_the_nearest_existing_directory_is_found_through_files(self) -> None:
        self.assertEqual("/r", guard.nearest_dir(self.files, "/r/new/dir/file.txt"))
        self.assertEqual("/r", guard.nearest_dir(self.files, "/r"))


if __name__ == "__main__":
    unittest.main()
