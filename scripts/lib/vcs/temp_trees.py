"""TEMPORARY WORKTREES a killed tool leaves behind, and the sweep that removes them at the next start (the pre-push hook's
`tmp.X/tree`, fail-before's `run.X/{before,after}`). A SIGKILL runs no `finally` and no trap, so cleanup on exit alone
cannot be enough: each run writes its pid to `<tmp>/owner.pid`, and the next run removes the registered worktrees whose
owner is dead (none named: dead), then the temporary directory, then runs `git worktree prune`.

  abandoned_trees(porcelain, belongs, alive)   pure: the worktrees of `git worktree list --porcelain` that `belongs`
                                                 says are a tool's temporary ones (the tree's own path) and whose
                                                 directory `alive` says no live run owns
  pid_alive(text)                              whether the pid in an owner file's text lives
  sweep(porcelain, belongs, alive, discard, prune)   `discard(tree)` each abandoned one, then `prune()`"""
from __future__ import annotations

import os
from typing import Callable, List

OWNER_FILE = "owner.pid"


def abandoned_trees(porcelain: str, belongs: Callable[[str], bool], alive: Callable[[str], bool]) -> List[str]:
    """The worktrees `belongs` claims whose temporary directory (the tree's parent) `alive` says no run owns."""
    trees = [line[len("worktree "):] for line in porcelain.split("\n") if line.startswith("worktree ")]
    return [tree for tree in trees if belongs(tree) and not alive(os.path.dirname(tree))]


def pid_alive(text: str) -> bool:
    """Whether the process an owner file names lives (no pid named: it does not)."""
    pid = text.strip()
    if not pid.isdigit():
        return False
    try:
        os.kill(int(pid), 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True  # another user's process: it exists
    return True


def sweep(porcelain: str, belongs: Callable[[str], bool], alive: Callable[[str], bool],
          discard: Callable[[str], None], prune: Callable[[], None]) -> None:
    for tree in abandoned_trees(porcelain, belongs, alive):
        discard(tree)
    prune()
