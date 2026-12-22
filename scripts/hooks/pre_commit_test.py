#!/usr/bin/env python3
"""THE PRE-COMMIT HOOK, black-box (scripts/hooks/pre-commit): a commit in a scratch clone's ROOT checkout is refused
(bypassable on purpose), one in its linked worktree goes through with the generated lists current, and an amend of a
commit origin holds is refused. The hook is driven as git drives it (`git commit` with core.hooksPath) and by path.
Passed unchanged on the bash hook and on its Python rewrite.
Run: python3 scripts/hooks/pre_commit_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from typing import Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "lib"))
from harness import cli_harness  # noqa: E402
from harness.cli_harness import Done, ToolCase  # noqa: E402

HOOK = "scripts/hooks/pre-commit"
TOOLS = [HOOK, "scripts/hooks/amend-guard", "scripts/ci/convergence_paths.py", "scripts/ci/gating_checks.py"]
FAILING = "import sys\nsys.exit(3)\n"


class PreCommitCase(ToolCase):
    TOOL = cli_harness.tool_path("scripts/hooks/pre-commit")

    def setUp(self) -> None:
        super().setUp()
        self.root = self.repo("clone", "-b", "main")
        self.write("clone/a.txt", "a\n")
        self.commit_tree(self.root, "base")
        self.wt = self.path("wt")
        self.git(self.root, "worktree", "add", "-q", "-b", "feature", self.wt)
        for checkout in ("clone", "wt"):
            self.sandbox(checkout, *TOOLS)
        with open(os.path.join(self.root, ".git", "info", "exclude"), "a") as f:
            f.write("scripts/\n")  # the hook copies themselves stay out of the commits below
        self.git(self.root, "config", "core.hooksPath", "scripts/hooks")

    def head(self, repo: str) -> str:
        return self.git(repo, "rev-parse", "HEAD")

    def commit_in(self, repo: str, message: str, *flags: str, env: Optional[Mapping[str, Optional[str]]] = None) -> Done:
        """`git commit` of every tracked change in `repo`, as a person runs it (the hook runs from core.hooksPath)."""
        try:
            return Done(0, cli_harness.scratch_git(repo, "commit", "-qa", *flags, "-m", message, extra={"AGENTCTL": "/nonexistent", **(env or {})}), "")
        except subprocess.CalledProcessError as refused:
            return Done(refused.returncode, refused.stdout or "", refused.stderr or "")

    def change(self, repo: str) -> None:
        with open(os.path.join(repo, "a.txt"), "a") as f:
            f.write("b\n")


class RootCheckoutTest(PreCommitCase):
    def test_a_commit_in_the_root_checkout_is_refused_saying_where_to_commit(self):
        before = self.head(self.root)
        self.change(self.root)
        done = self.commit_in(self.root, "in the root")
        self.assertNotEqual(0, done.code, done.output)
        self.assertEqual(before, self.head(self.root))
        self.assertIn(f"pre-commit: refusing to commit in the ROOT checkout ({self.root}).", done.stderr)
        self.assertIn("  git worktree add -b <branch> ../wt/movies-<name> origin/main", done.stderr)
        self.assertIn("Bypass on purpose: ALLOW_ROOT_COMMIT=1 git commit ...  (or --no-verify)", done.stderr)

    def test_allow_root_commit_lets_a_person_commit_there_on_purpose(self):
        self.change(self.root)
        done = self.commit_in(self.root, "on purpose", env={"ALLOW_ROOT_COMMIT": "1"})
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("on purpose", self.git(self.root, "log", "-1", "--format=%s"))

    def test_an_empty_bypass_variable_is_no_bypass(self):
        self.change(self.root)
        self.assertNotEqual(0, self.commit_in(self.root, "empty", env={"ALLOW_ROOT_COMMIT": ""}).code)

    def test_run_by_path_the_root_checkout_exits_1_and_a_worktree_exits_0(self):
        root = self.run_tool(cwd=self.root, tool=f"{self.root}/{HOOK}", env={"AGENTCTL": "/nonexistent"})
        self.assertEqual(1, root.code, root.output)
        self.assertEqual("", root.stdout)
        self.assertTrue(root.stderr.startswith(f"pre-commit: refusing to commit in the ROOT checkout ({self.root})."))
        wt = self.run_tool(cwd=self.wt, tool=f"{self.wt}/{HOOK}", env={"AGENTCTL": "/nonexistent"})
        self.assertEqual((0, "", ""), (wt.code, wt.stdout, wt.stderr))

    def test_a_commit_in_a_linked_worktree_goes_through(self):
        before = self.head(self.wt)
        self.change(self.wt)
        done = self.commit_in(self.wt, "in the worktree")
        self.assertEqual(0, done.code, done.output)
        self.assertNotEqual(before, self.head(self.wt))


class GeneratedListsTest(PreCommitCase):
    def stage_leg(self) -> None:
        self.write("wt/.github/convergence-paths.txt", "# paths\nworker/src/main/**\n")
        self.write("wt/.github/workflows/identity-model-convergence.yml",
                   "jobs:\n  x:\n    steps:\n      - run: .github/scripts/leg-helper.sh\n")
        self.write("wt/.github/workflows/country-convergence-leg.yml", "")
        self.write("wt/.github/scripts/leg-helper.sh", "")
        self.git(self.wt, "add", "-f", ".github", "scripts/ci/convergence_paths.py")

    def test_a_commit_making_a_leg_run_a_new_helper_lists_it_in_the_same_commit(self):
        self.stage_leg()
        done = self.commit_in(self.wt, "a leg runs a new helper")
        self.assertEqual(0, done.code, done.output)
        self.assertIn(".github/scripts/leg-helper.sh", self.git(self.wt, "show", "HEAD:.github/convergence-paths.txt").splitlines())

    def test_a_generator_that_fails_refuses_the_commit_saying_which(self):
        self.stage_leg()
        self.write("wt/scripts/ci/convergence_paths.py", FAILING)
        before = self.head(self.wt)
        done = self.commit_in(self.wt, "broken generator")
        self.assertNotEqual(0, done.code, done.output)
        self.assertEqual(before, self.head(self.wt))
        self.assertIn("pre-commit: scripts/ci/convergence_paths.py --write failed", done.stderr)

    def test_the_gating_checks_sync_runs_and_its_result_joins_the_commit(self):
        self.write("wt/.github/gating-checks.tsv", "rows\n")
        self.write("wt/scripts/ci/gating_checks.py",
                   "import sys\nopen('.github/gating-checks.tsv', 'a').write(' '.join(sys.argv[1:]) + '\\n')\n")
        self.git(self.wt, "add", "-f", ".github/gating-checks.tsv")
        done = self.commit_in(self.wt, "gating")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("rows\nsync\n", self.git(self.wt, "show", "HEAD:.github/gating-checks.tsv") + "\n")

    def test_a_failing_gating_sync_refuses_the_commit_saying_which(self):
        self.write("wt/.github/gating-checks.tsv", "rows\n")
        self.write("wt/scripts/ci/gating_checks.py", FAILING)
        self.git(self.wt, "add", "-f", ".github/gating-checks.tsv")
        before = self.head(self.wt)
        done = self.commit_in(self.wt, "gating broken")
        self.assertNotEqual(0, done.code, done.output)
        self.assertEqual(before, self.head(self.wt))
        self.assertIn("pre-commit: scripts/ci/gating_checks.py sync failed", done.stderr)


class NoBytecodeTest(PreCommitCase):
    def test_the_hook_and_the_lists_it_regenerates_leave_no_bytecode_in_the_checkout(self):
        self.write("wt/.github/convergence-paths.txt", "# paths\nworker/src/main/**\n")
        self.write("wt/.github/workflows/identity-model-convergence.yml", "jobs: {}\n")
        self.git(self.wt, "add", "-f", ".github")
        done = self.commit_in(self.wt, "lists regenerated", env={"PYTHONDONTWRITEBYTECODE": None})
        self.assertEqual(0, done.code, done.output)
        left = [d for d, _, _ in os.walk(os.path.join(self.wt, "scripts")) if os.path.basename(d) == "__pycache__"]
        self.assertEqual([], left)


class AmendGuardTest(PreCommitCase):
    def test_an_amend_of_a_commit_origin_holds_is_refused_unless_allowed(self):
        self.git(self.wt, "update-ref", "refs/remotes/origin/main", "HEAD")
        before = self.head(self.wt)
        done = self.commit_in(self.wt, "amended", "--amend")
        self.assertNotEqual(0, done.code, done.output)
        self.assertEqual(before, self.head(self.wt))
        self.assertIn("origin already has it", done.stderr)
        allowed = self.commit_in(self.wt, "amended", "--amend", env={"KINOWO_ALLOW_AMEND": "1"})
        self.assertEqual(0, allowed.code, allowed.output)
        self.assertNotEqual(before, self.head(self.wt))

    def test_an_amend_of_an_unpushed_commit_goes_through(self):
        done = self.commit_in(self.wt, "amended", "--amend")
        self.assertEqual(0, done.code, done.output)


if __name__ == "__main__":
    unittest.main()
