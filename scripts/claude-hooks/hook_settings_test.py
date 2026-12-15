#!/usr/bin/env python3
""".claude/settings.json's hook commands, run as Claude Code runs them (a shell, $CLAUDE_PROJECT_DIR, the event on stdin).

A session outlives its worktree when it removes it after landing. python3 exits 2 on a script it cannot open, and a
hook's exit 2 BLOCKS: every later prompt was refused (2026-12-15). So each command falls back to the root checkout's
copy of its script, and with neither there lets the session go on."""
from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest

REPO = os.path.realpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
HOOKS = "scripts/claude-hooks"
ECHO = "import sys; print(sys.argv); sys.exit(int(sys.stdin.read()))\n"


def commands() -> list[str]:
    with open(os.path.join(REPO, ".claude", "settings.json"), encoding="utf-8") as settings:
        events = json.load(settings)["hooks"]
    return [hook["command"] for groups in events.values() for group in groups for hook in group["hooks"]]


def lay_down_scripts(checkout: str) -> None:
    """Every hook script's name in `checkout`, each a stand-in printing its arguments and exiting as stdin says."""
    os.makedirs(os.path.join(checkout, HOOKS))
    for name in os.listdir(os.path.join(REPO, HOOKS)):
        with open(os.path.join(checkout, HOOKS, name), "w", encoding="utf-8") as script:
            script.write(ECHO)


class HookSettingsTest(unittest.TestCase):
    def setUp(self) -> None:
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.home = os.path.join(scratch.name, "home")
        self.root = os.path.join(self.home, "projects", "movies")
        self.worktree = os.path.join(scratch.name, "a worktree")
        os.makedirs(self.home)

    def run_hook(self, command: str, exit_code: int) -> subprocess.CompletedProcess[str]:
        environment = dict(os.environ, HOME=self.home, CLAUDE_PROJECT_DIR=self.worktree)
        return subprocess.run(["/bin/sh", "-c", command], input=str(exit_code), env=environment,
                              capture_output=True, text=True, timeout=30, check=False)

    def assert_runs_from(self, checkout: str) -> None:
        for command in commands():
            for exit_code in (0, 2):
                with self.subTest(command=command, exit_code=exit_code):
                    result = self.run_hook(command, exit_code)
                    self.assertEqual(result.returncode, exit_code, result.stderr)
                    self.assertIn(f"['{checkout}/{HOOKS}/", result.stdout)
                    self.assertEqual(result.stdout.count("\n"), 1, "the script runs once")

    def test_the_project_directorys_own_script_runs(self) -> None:
        lay_down_scripts(self.worktree)
        lay_down_scripts(self.root)
        self.assert_runs_from(self.worktree)

    def test_a_removed_worktree_falls_back_to_the_root_checkout(self) -> None:
        lay_down_scripts(self.root)
        self.assert_runs_from(self.root)

    def test_with_neither_checkout_the_session_goes_on(self) -> None:
        for command in commands():
            with self.subTest(command=command):
                self.assertEqual(self.run_hook(command, 2).returncode, 0)

    def test_every_script_named_exists(self) -> None:
        for command in commands():
            with self.subTest(command=command):
                names = [word for word in os.listdir(os.path.join(REPO, HOOKS)) if f"{HOOKS}/{word}\"" in command]
                self.assertEqual(len(names), 1)


if __name__ == "__main__":
    unittest.main()
