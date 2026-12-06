#!/usr/bin/env python3
"""The tool catalogue regenerated after a land's rebase, committed on its own when the rebase left docs/tools.md stale.

docs/tools.md is a pure function of the tree (scripts/tool_catalogue.py). Another lane's tool landing on main while this
one waited makes the page stale after agentctl's rebase, and the pre-push `catalogue` check refused four lands for that
alone on 2026-12-06 (5-7 minutes each). scripts/land-before-queue runs this beside the identity stamp carry; the check
still refuses a stale page on a hand push.

    python3 scripts/regenerate_tool_catalogue.py     # from the repository: exit 0 always, saying what it did

A catalogue that will not regenerate, or a commit that fails, is said and leaves the push as it was (exit 0)."""
from __future__ import annotations

import enum
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
from processes import tool_python  # noqa: E402
import tool_process  # noqa: E402

CATALOGUE = "docs/tools.md"
MESSAGE = "docs/tools.md regenerated after rebase"


class Outcome(enum.Enum):
    FAILED = "the tool catalogue did not regenerate: the push goes as it was"
    CURRENT = f"{CATALOGUE} is current"
    STALE = f"{CATALOGUE} regenerated and committed"


def decide(exit_code: int, unchanged: bool) -> Outcome:
    """What the regenerated page says: the catalogue's exit code, and whether the page is as it was."""
    return Outcome.FAILED if exit_code != 0 else Outcome.CURRENT if unchanged else Outcome.STALE


def describe(outcome: Outcome, committed: bool) -> str:
    """The line a land prints: the outcome, or that a stale page could not be committed."""
    return f"could not commit {CATALOGUE}: the push goes as it was" if outcome is Outcome.STALE and not committed else outcome.value


def commit_page(git: tool_git.Git) -> bool:
    """Commit the regenerated page alone, unsigned (a land's own commit): whether it did."""
    return git.ok("add", "--", CATALOGUE) and git.call(
        "commit", "-q", "-m", MESSAGE, "--", CATALOGUE, options=("-c", "commit.gpgsign=false")).code == 0


def regenerate(git: tool_git.Git, runner: tool_process.Runner) -> str:
    """Rewrite the catalogue over the tree and commit it when it changed: what happened, in a line."""
    tool = os.path.join(git.root, "scripts", "tool_catalogue.py")
    code = runner.capture(tool_process.Command(tool_python.isolated(tool, python=sys.executable), git.env, cwd=git.root)).code
    outcome = decide(code, git.ok("diff", "--quiet", "--", CATALOGUE, quiet=True))
    return describe(outcome, outcome is Outcome.STALE and commit_page(git))


def main() -> int:
    root = tool_git.Git.here().line("rev-parse", "--show-toplevel")
    if root:
        print(f"land-before-queue: {regenerate(tool_git.Git.here(root), tool_git.shared_runner())}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
