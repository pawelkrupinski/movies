#!/usr/bin/env python3
"""THE PRE-PUSH HOOK'S ENTRY, black-box (scripts/hooks/pre-push): what it hands scripts/pre_push.py and from where -- a
plan mode answered by the copy asked, a push run from the checkout's root with git's variables cleared, the hand-over to
the pushing worktree's own copy under an absolute core.hooksPath. The selection itself is scripts/pre_push_test.py's and the
run's scripts/pre_push_run_test.py's; this file holds only the entry, so scripts/pre_push.py is a STUB here that records
how it was started. Passed unchanged on the shell hook and on its Python rewrite.
Run: python3 scripts/hooks/pre_push_test.py"""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), ".."))
from pre_push_fixture import HOOK, PlanCase, plain, write_files  # noqa: E402

PLAN_MODES = ["--plan", "--compile-plan", "--coupling-plan", "--quality-plan", "--js-quality-plan", "--py-quality-plan",
              "--identity-change", "--unit-plan", "--unit-universe", "--source-lints", "--lint-plan",
              "--per-file-lints", "--script-test-plan", "--failure-summary"]
DRY_RUNS = ["--range", "--checks-only", "--fast-only", "--verify-only", "--check"]
CLEARED = ["GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE", "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES",
           "GIT_COMMON_DIR", "GIT_PREFIX"]
STUB = '''import json, os, sys
GIT_CLEARED = {cleared}
with open(os.environ["STUB_LOG"], "a") as log:
    log.write(json.dumps({"stub": os.path.realpath(__file__), "argv": sys.argv[1:], "cwd": os.path.realpath(os.getcwd()),
                          "isolated": sys.flags.isolated, "no_bytecode": os.environ.get("PYTHONDONTWRITEBYTECODE"),
                          "cleared": sorted(k for k in os.environ if k in GIT_CLEARED),
                          "delegated": os.environ.get("PREPUSH_DELEGATED_FROM"), "stdin": sys.stdin.read()}) + "\\n")
sys.exit(int(os.environ.get("STUB_EXIT", "0")))
'''.replace("{cleared}", repr(set(CLEARED)))
ABSOLUTE_WARNING = "core.hooksPath is absolute"


class EntryCase(PlanCase):
    """The scratch checkout with scripts/pre_push.py replaced by a recorder, in git history (a worktree gets it too)."""

    def setUp(self) -> None:
        super().setUp()
        write_files(self.checkout, {"scripts/pre_push.py": STUB})
        self.commit_tree(self.checkout, "a recording pre_push.py")
        self.log = self.path("stub.log")

    def started(self) -> List[Dict[str, object]]:
        if not os.path.exists(self.log):
            return []
        return [json.loads(line) for line in self.read("stub.log").splitlines()]

    def enter(self, *args: str, cwd: Optional[str] = None, tool: Optional[str] = None, stdin: str = "",
              env: Optional[Dict[str, Optional[str]]] = None):
        return self.run_tool(*args, env={"STUB_LOG": self.log, **(env or {})}, cwd=cwd or self.checkout,
                             stdin=stdin, tool=tool or f"{self.checkout}/{HOOK}")


class PlanModeEntryTest(EntryCase):
    def test_every_plan_mode_goes_to_the_copy_asked_with_its_own_arguments(self):
        for mode in PLAN_MODES:
            with self.subTest(mode=mode):
                self.assertEqual(0, self.enter(mode, "x", "y", stdin="paths\n").code)
        seen = self.started()
        self.assertEqual([[f"{self.checkout}/{HOOK}", mode, "x", "y"] for mode in PLAN_MODES], [s["argv"] for s in seen])
        self.assertEqual({self.checkout + "/scripts/pre_push.py"}, {s["stub"] for s in seen})
        self.assertEqual({1}, {s["isolated"] for s in seen})
        self.assertEqual({"paths\n"}, {s["stdin"] for s in seen})

    def test_a_plan_mode_runs_where_it_was_asked_with_the_environment_it_had(self):
        sub = self.path("repo", "scripts")
        self.enter("--plan", cwd=sub, env={"GIT_DIR": "/nowhere", "PREPUSH_DELEGATED_FROM": "/elsewhere"})
        [seen] = self.started()
        self.assertEqual((sub, ["GIT_DIR"], "/elsewhere"), (seen["cwd"], seen["cleared"], seen["delegated"]))

    def test_a_plan_mode_hands_the_exit_status_back(self):
        self.assertEqual(7, self.enter("--plan", env={"STUB_EXIT": "7"}).code)

    def test_a_plan_mode_never_hands_over_to_another_checkout(self):
        wt = self.path("wt")
        self.git(self.checkout, "worktree", "add", "-q", "-b", "feature", wt)
        self.git(self.checkout, "config", "core.hooksPath", f"{self.checkout}/scripts/hooks")
        done = self.enter("--lint-plan", cwd=wt)
        self.assertEqual((0, [self.checkout + "/scripts/pre_push.py"]), (done.code, [s["stub"] for s in self.started()]))
        self.assertNotIn(ABSOLUTE_WARNING, done.stderr)


class RunEntryTest(EntryCase):
    def test_a_push_runs_from_the_root_with_git_s_variables_cleared(self):
        done = self.enter("origin", "url", cwd=self.path("repo", "scripts"), stdin="refs\n",
                          env={"GIT_DIR": self.path("repo", ".git"), "GIT_INDEX_FILE": "x", "GIT_PREFIX": "scripts/"})
        self.assertEqual(0, done.code, done.output)
        [seen] = self.started()
        self.assertEqual([f"{self.checkout}/{HOOK}", "--run", "origin", "url"], seen["argv"])
        self.assertEqual((self.checkout, [], "1", 1, "refs\n"),
                         (seen["cwd"], seen["cleared"], seen["no_bytecode"], seen["isolated"], seen["stdin"]))

    def test_a_dry_run_is_handed_its_range(self):
        for mode in DRY_RUNS:
            with self.subTest(mode=mode):
                self.enter(mode, "A..B")
        self.assertEqual([[f"{self.checkout}/{HOOK}", "--run", mode, "A..B"] for mode in DRY_RUNS],
                         [s["argv"] for s in self.started()])

    def test_the_run_s_exit_status_is_the_hook_s(self):
        self.assertEqual(1, self.enter("origin", "url", env={"STUB_EXIT": "1"}).code)
        self.assertEqual(75, self.enter("--range", "A..B", env={"STUB_EXIT": "75"}).code)

    def test_outside_a_checkout_it_exits_1_saying_what_git_said(self):
        os.makedirs(self.path("elsewhere"))
        done = self.enter("origin", "url", cwd=self.path("elsewhere"), env={"GIT_CEILING_DIRECTORIES": self.path()})
        self.assertEqual((1, []), (done.code, self.started()))
        self.assertIn("not a git repository", done.stderr)


class HandOverTest(EntryCase):
    """core.hooksPath rewritten to the root checkout's absolute path: a push from a worktree runs the WORKTREE's copy."""

    def setUp(self) -> None:
        super().setUp()
        self.wt = self.path("wt")
        self.git(self.checkout, "worktree", "add", "-q", "-b", "feature", self.wt)
        self.root_hook = f"{self.checkout}/{HOOK}"

    def push_from_worktree(self, hooks_path: str, **env: Optional[str]):
        self.git(self.checkout, "config", "core.hooksPath", hooks_path)
        return self.enter("origin", "url", cwd=self.wt, tool=self.root_hook, env=dict(env))

    def test_an_absolute_hooks_path_runs_the_worktrees_own_copy_and_warns(self):
        done = self.push_from_worktree(f"{self.checkout}/scripts/hooks")
        self.assertEqual(0, done.code, done.output)
        [seen] = self.started()
        self.assertEqual((self.wt + "/scripts/pre_push.py", [f"{self.wt}/{HOOK}", "--run", "origin", "url"], self.wt, None),
                         (seen["stub"], seen["argv"], seen["cwd"], seen["delegated"]))
        self.assertIn(f"! pre-push core.hooksPath is absolute ({self.checkout}/scripts/hooks)", plain(done.stderr))
        self.assertIn("scripts/install-hooks.sh sets it back to the relative scripts/hooks", done.stderr)

    def test_a_relative_hooks_path_runs_the_worktrees_hook_itself_without_a_warning(self):
        self.git(self.checkout, "config", "core.hooksPath", "scripts/hooks")
        done = self.enter("origin", "url", cwd=self.wt, tool=f"{self.wt}/{HOOK}")
        [seen] = self.started()
        self.assertEqual((self.wt + "/scripts/pre_push.py", None), (seen["stub"], seen["delegated"]))
        self.assertNotIn(ABSOLUTE_WARNING, done.stderr)

    def test_the_copy_of_the_pushing_checkout_itself_is_not_handed_over(self):
        self.git(self.checkout, "config", "core.hooksPath", f"{self.checkout}/scripts/hooks")
        done = self.enter("origin", "url", tool=self.root_hook)
        self.assertEqual([self.checkout + "/scripts/pre_push.py"], [s["stub"] for s in self.started()])
        self.assertIn(ABSOLUTE_WARNING, done.stderr)

    def test_a_hook_already_handed_over_to_runs_itself(self):
        done = self.push_from_worktree(f"{self.checkout}/scripts/hooks", PREPUSH_DELEGATED_FROM="/elsewhere")
        self.assertEqual([self.checkout + "/scripts/pre_push.py"], [s["stub"] for s in self.started()])
        self.assertNotIn(ABSOLUTE_WARNING, done.stderr)

    def test_a_dry_run_names_the_file_it_means(self):
        self.git(self.checkout, "config", "core.hooksPath", f"{self.checkout}/scripts/hooks")
        for mode in DRY_RUNS:
            with self.subTest(mode=mode):
                self.enter(mode, "A..B", cwd=self.wt, tool=self.root_hook)
        self.assertEqual({self.checkout + "/scripts/pre_push.py"}, {s["stub"] for s in self.started()})

    def test_a_worktree_without_a_copy_of_its_own_runs_the_one_git_started(self):
        self.git(self.wt, "rm", "-q", "-r", "scripts/hooks")
        self.git(self.wt, "commit", "-q", "-m", "no hook here")
        self.push_from_worktree(f"{self.checkout}/scripts/hooks")
        self.assertEqual([self.checkout + "/scripts/pre_push.py"], [s["stub"] for s in self.started()])


if __name__ == "__main__":
    unittest.main()
