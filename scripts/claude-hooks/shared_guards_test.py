#!/usr/bin/env python3
"""movies runs agentctl's SHARED guards (the owner, 2026-12-28: "share these"): masked-exit, foreground-wait,
unbounded-poll and root-checkout are ~/bin/claude-hooks/<guard>-guard, one copy for every repository (their code and
specs: ~/bin/lib/agentctl/claudehooks.py, ~/bin/tests/test_claude_hooks.py), given movies' table, .claude/guards.tsv.

Held here: .claude/settings.json wires each of them, at every hook point the in-tree copies had, with the table; every
in-tree hook it still names exists; the table's rows are settings the guards read. Where agentctl is installed (the
laptop; CI has no ~/bin), each guard is run EXACTLY as settings.json writes its command -- through `sh -c`, with HOME and
CLAUDE_PROJECT_DIR set -- and must deny the shape it exists for: the installed path fires, with movies' table."""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from typing import Any, Dict, List, Tuple

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
SETTINGS = os.path.join(REPO, ".claude", "settings.json")
TABLE = os.path.join(REPO, ".claude", "guards.tsv")
INSTALLED = os.path.join(os.path.expanduser("~"), "bin", "claude-hooks")
SHARED = '"$HOME/bin/claude-hooks/{guard}"'
WITH_TABLE = '--table "$CLAUDE_PROJECT_DIR/.claude/guards.tsv"'
SETTINGS_KEYS = {"test-runner", "log-example", "wait-for", "ci-wait", "worktree", "root-command"}


def hooks() -> List[Tuple[str, str, str]]:
    """(event, matcher, command) of every hook settings.json wires."""
    with open(SETTINGS) as handle:
        settings: Dict[str, Any] = json.load(handle)
    return [(event, group.get("matcher", ""), hook["command"])
            for event, groups in settings["hooks"].items() for group in groups for hook in group["hooks"]]


def command_of(event: str, matcher: str, guard: str, mode: str = "") -> str:
    found = [c for e, m, c in hooks() if e == event and m == matcher and c.startswith(SHARED.format(guard=guard))
             and (not mode or c.split()[1:2] == [mode])]
    if len(found) != 1:
        raise AssertionError(f"{event} {matcher}: expected one {guard} {mode} hook, found {found}")
    return found[0]


def git(cwd: str, *args: str) -> None:
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Spec",
               GIT_AUTHOR_EMAIL="spec@example.test", GIT_COMMITTER_NAME="Spec", GIT_COMMITTER_EMAIL="spec@example.test")
    subprocess.run(["git", "-C", cwd, *args], env=env, check=True, capture_output=True)


class Wiring(unittest.TestCase):
    def test_every_shared_guard_is_wired_with_the_table(self):
        points = [("SessionStart", "", "root-checkout-guard", "session-start"),
                  ("PreToolUse", "Edit|Write|MultiEdit|NotebookEdit", "root-checkout-guard", "edit"),
                  ("PreToolUse", "Bash", "root-checkout-guard", "bash-pre"),
                  ("PostToolUse", "Bash", "root-checkout-guard", "bash-post"),
                  ("PreToolUse", "Bash", "masked-exit-guard", ""),
                  ("PreToolUse", "Bash", "foreground-wait-guard", ""),
                  ("PreToolUse", "Bash", "unbounded-poll-guard", "")]
        for event, matcher, guard, mode in points:
            with self.subTest(guard=guard, mode=mode):
                self.assertTrue(command_of(event, matcher, guard, mode).endswith(WITH_TABLE))

    def test_every_in_tree_hook_named_exists(self):
        for _, _, command in hooks():
            if "$CLAUDE_PROJECT_DIR/scripts/" in command:
                path = command.split('"$CLAUDE_PROJECT_DIR/')[1].split('"')[0]
                with self.subTest(path):
                    self.assertTrue(os.path.isfile(os.path.join(REPO, path)), command)

    def test_the_table_holds_only_settings_the_guards_read(self):
        with open(TABLE) as handle:
            rows = [line.split("\t") for line in handle.read().splitlines() if line.strip() and not line.startswith("#")]
        self.assertEqual(set(), {row[0] for row in rows} - SETTINGS_KEYS)
        self.assertTrue(all(len(row) >= 2 and row[1] for row in rows), rows)
        self.assertIn("sbt-warm", " ".join(row[1] for row in rows if row[0] == "test-runner"))


@unittest.skipUnless(os.path.isdir(INSTALLED), "agentctl's guards are not installed here (no ~/bin/claude-hooks)")
class InstalledGuardsFire(unittest.TestCase):
    """Each guard run the way Claude Code runs it, from a scratch clone holding movies' table (so the root checkout is
    the scratch one, never the real one)."""

    def setUp(self) -> None:
        self.work = os.path.realpath(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.work, True)
        self.root, self.worktree = os.path.join(self.work, "clone"), os.path.join(self.work, "wt")
        os.makedirs(os.path.join(self.root, ".claude"))
        shutil.copy(TABLE, os.path.join(self.root, ".claude", "guards.tsv"))
        with open(os.path.join(self.root, "a.txt"), "w") as handle:
            handle.write("a\n")
        git(self.work, "init", "-q", "-b", "main", self.root)
        git(self.root, "add", "-A")
        git(self.root, "commit", "-qm", "base")
        git(self.root, "worktree", "add", "-q", "-b", "feature", self.worktree)

    def run_hook(self, command: str, event: Dict[str, Any]) -> Tuple[int, str]:
        env = {**os.environ, "HOME": os.path.expanduser("~"), "CLAUDE_PROJECT_DIR": self.worktree,
               "TMPDIR": self.work}
        done = subprocess.run(["sh", "-c", command], input=json.dumps(event), env=env, capture_output=True, text=True,
                              timeout=60)
        return done.returncode, done.stderr

    def bash(self, command: str, background: bool = False, cwd: str = "") -> Dict[str, Any]:
        return {"session_id": "s", "tool_name": "Bash", "cwd": cwd or self.worktree,
                "tool_input": {"command": command, "run_in_background": background}}

    def test_masked_exit_denies_a_test_run_piped_into_tail(self):
        code, stderr = self.run_hook(command_of("PreToolUse", "Bash", "masked-exit-guard"),
                                     self.bash("scripts/sbt-warm testUnit 2>&1 | tail -40"))
        self.assertEqual((2, True), (code, "scripts/sbt-warm \"<cmd>\" > \"$log\"" in stderr), stderr)

    def test_foreground_wait_denies_a_long_wait(self):
        code, stderr = self.run_hook(command_of("PreToolUse", "Bash", "foreground-wait-guard"),
                                     self.bash("scripts/wait-for f x --timeout 600"))
        self.assertEqual(2, code, stderr)

    def test_unbounded_poll_denies_a_background_loop_and_names_movies_wait_for(self):
        code, stderr = self.run_hook(command_of("PreToolUse", "Bash", "unbounded-poll-guard"),
                                     self.bash("until grep -q DONE log; do sleep 10; done", background=True))
        self.assertEqual((2, True), (code, "`scripts/wait-for log --contains DONE --timeout 2h --poll 10`" in stderr),
                         stderr)

    def test_root_checkout_denies_an_edit_and_the_dev_server_in_the_root(self):
        edit = {"session_id": "s", "tool_name": "Write", "tool_input": {"file_path": os.path.join(self.root, "a.txt")}}
        code, stderr = self.run_hook(command_of("PreToolUse", "Edit|Write|MultiEdit|NotebookEdit", "root-checkout-guard",
                                                "edit"), edit)
        self.assertEqual((2, True), (code, "../wt/movies-<name>" in stderr), stderr)
        code, stderr = self.run_hook(command_of("PreToolUse", "Bash", "root-checkout-guard", "bash-pre"),
                                     self.bash("sbt web/run", cwd=self.root))
        self.assertEqual((2, True), (code, "scripts/review-server" in stderr), stderr)

    def test_root_checkout_allows_the_worktree(self):
        edit = {"session_id": "s", "tool_name": "Write", "tool_input": {"file_path": os.path.join(self.worktree, "a.txt")}}
        code, stderr = self.run_hook(command_of("PreToolUse", "Edit|Write|MultiEdit|NotebookEdit", "root-checkout-guard",
                                                "edit"), edit)
        self.assertEqual(0, code, stderr)


if __name__ == "__main__":
    unittest.main()
