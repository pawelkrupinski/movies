#!/usr/bin/env python3
"""The tool catalogue regenerated after a land's rebase, committed on its own when the rebase left docs/tools.md stale.

docs/tools.md is a pure function of the tree (scripts/tool_catalogue.py). Another lane's tool landing on main while this
one waited makes the page stale after agentctl's rebase, and the pre-push `catalogue` check refused four lands for that
alone on 2026-12-06 (5-7 minutes each). scripts/land-before-queue runs this beside the identity stamp carry; the check
still refuses a stale page on a hand push.

    python3 scripts/regenerate_tool_catalogue.py     # from the repository: exit 0 always, saying what it did

A catalogue that will not regenerate, or a commit that fails, is said and leaves the push as it was (exit 0)."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
from processes import tool_python  # noqa: E402
import tool_process  # noqa: E402

CATALOGUE = "docs/tools.md"
MESSAGE = "docs/tools.md regenerated after rebase"


def regenerate(git: tool_git.Git, runner: tool_process.Runner, env: dict[str, str]) -> str:
    """Rewrite the catalogue over the tree and commit it when it changed: what happened, in a line."""
    tool = os.path.join(git.root, "scripts", "tool_catalogue.py")
    done = runner.capture(tool_process.Command(tool_python.isolated(tool, python=sys.executable), env, cwd=git.root))
    if done.code != 0:
        return "the tool catalogue did not regenerate: the push goes as it was"
    if git.ok("diff", "--quiet", "--", CATALOGUE, quiet=True):
        return f"{CATALOGUE} is current"
    committed = git.ok("add", "--", CATALOGUE) and git.call(
        "commit", "-q", "-m", MESSAGE, "--", CATALOGUE, options=("-c", "commit.gpgsign=false")).code == 0
    return f"{CATALOGUE} regenerated and committed" if committed else f"could not commit {CATALOGUE}: the push goes as it was"


def main() -> int:
    git = tool_git.Git.here(os.getcwd())
    root = git.line("rev-parse", "--show-toplevel")
    if not root or not os.path.isfile(os.path.join(root, "scripts", "tool_catalogue.py")):
        return 0
    print(f"land-before-queue: {regenerate(tool_git.Git.here(root), tool_git.shared_runner(), dict(os.environ))}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
