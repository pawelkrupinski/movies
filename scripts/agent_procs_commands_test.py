#!/usr/bin/env python3
"""agent_procs_core's reads through an injected runner, clock value and liveness check: no process started."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import agent_procs_core as core  # noqa: E402
import agent_procs_watchers as watchers  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class Answers(tool_process.RecordingRunner):
    def __init__(self, by_subcommand: "dict[str, tool_process.Captured]") -> None:
        super().__init__()
        self.by_subcommand = by_subcommand

    def captured(self, command: tool_process.Command) -> tool_process.Captured:
        return self.by_subcommand.get(command.argv[3] if command.argv[0] == "git" else command.argv[0],
                                      tool_process.Captured(0, "", ""))


ENV = {"GIT_DIR": "/elsewhere", "HOME": "/h", "AGENT_PROCS_PS_COMMAND": "fake-ps -x"}


class CommandsTest(unittest.TestCase):
    def test_the_commands_run_without_the_git_variables_and_with_the_rest(self) -> None:
        runner = tool_process.RecordingRunner()
        core.Commands(runner, ENV).git("/r", "status")
        self.assertEqual({"HOME": "/h", "AGENT_PROCS_PS_COMMAND": "fake-ps -x"}, dict(runner.commands[0].env))
        self.assertEqual(["git", "-C", "/r", "status"], list(runner.commands[0].argv))

    def test_the_process_table_comes_from_the_overriding_command_when_the_environment_names_one(self) -> None:
        runner = Answers({"fake-ps": tool_process.Captured(0, "  7  1  2048  0:01.00  05:00 sbt\n", "")})
        found = core.processes(core.Commands(runner, ENV), ENV)
        self.assertEqual(["sbt"], [p.command for p in found.values()])
        self.assertEqual(["fake-ps", "-x"], list(runner.commands[0].argv))

    def test_a_worktree_is_read_with_the_given_now_and_the_given_liveness(self) -> None:
        files = Files.in_memory()
        files.write_text("/w/f", "x")
        runner = Answers({"log": tool_process.Captured(0, "900\n", ""), "cherry": tool_process.Captured(0, "+ a\n- b\n", ""),
                          "status": tool_process.Captured(0, " M f\n", "")})
        tree = core.Worktree("/w", "b", "locked by pid 42")
        core.inspect([tree], "/root", "origin/main", files, core.Commands(runner, {}), 1000.0, lambda pid: pid == 42)
        self.assertEqual((1, 1, 100.0, 42, True), (tree.dirty, tree.unmerged, tree.commit_age, tree.lock_pid, tree.live_owner))
        self.assertEqual("keep", tree.suggestion)

    def test_a_git_that_fails_makes_the_tree_unreadable(self) -> None:
        files = Files.in_memory()
        files.write_text("/w/f", "x")
        runner = Answers({"status": tool_process.Captured(128, "", "fatal")})
        tree = core.Worktree("/w", "b", None)
        core.inspect([tree], "/root", "origin/main", files, core.Commands(runner, {}), 1000.0, lambda pid: False)
        self.assertEqual(("keep", True), (tree.suggestion, tree.unreadable))

    def test_an_environment_override_command_gives_the_session_lines_otherwise_the_proc_file(self) -> None:
        runner = Answers({"fake-env": tool_process.Captured(0, "5 CLAUDE_PID=1 CLAUDE_CODE_SESSION_ID=s\n", "")})
        env = {"AGENT_PROCS_ENV_COMMAND": "fake-env"}
        lines = watchers.environment_lines(Files.in_memory(), core.Commands(runner, env), env, {5})
        self.assertEqual(["5 CLAUDE_PID=1 CLAUDE_CODE_SESSION_ID=s"], lines)


if __name__ == "__main__":
    unittest.main()
