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
from typing import TYPE_CHECKING, Callable, List

from processes import machine
from seams.tool_files import Disk

if TYPE_CHECKING:  # the pre-push hook's copied tree has no tool_git: the type is only read by the checker
    from tool_git import Git

OWNER_FILE = "owner.pid"


def abandoned_trees(porcelain: str, belongs: Callable[[str], bool], alive: Callable[[str], bool]) -> List[str]:
    """The worktrees `belongs` claims whose temporary directory (the tree's parent) `alive` says no run owns."""
    trees = [line[len("worktree "):] for line in porcelain.split("\n") if line.startswith("worktree ")]
    return [tree for tree in trees if belongs(tree) and not alive(os.path.dirname(tree))]


def pid_alive(text: str) -> bool:
    """Whether the process an owner file names lives (no pid named: it does not)."""
    pid = text.strip()
    return pid.isdigit() and machine.output(["kill", "-0", pid])[0] == 0


def under(base: str, prefix: str) -> Callable[[str], bool]:
    """`belongs` for trees laid out `<base>/<prefix>X/<side>`."""
    real = os.path.realpath(base)

    def belongs(tree: str) -> bool:
        work = os.path.dirname(tree)
        return os.path.basename(work).startswith(prefix) and os.path.dirname(work) == real

    return belongs


def claim(files: Disk, tmp: str) -> None:
    """`tmp` marked as this process's."""
    files.write(f"{tmp}/{OWNER_FILE}", str(os.getpid()).encode())


def owner_file_alive(files: Disk) -> Callable[[str], bool]:
    """`alive` for directories holding an owner file (none readable: no owner), the pid inside living."""
    def alive(tmp: str) -> bool:
        try:
            return pid_alive(files.read(f"{tmp}/{OWNER_FILE}").decode())
        except OSError:
            return False

    return alive


def sweep(porcelain: str, belongs: Callable[[str], bool], alive: Callable[[str], bool],
          discard: Callable[[str], object], prune: Callable[[], object]) -> None:
    for tree in abandoned_trees(porcelain, belongs, alive):
        discard(tree)
    prune()


def sweep_git(git: "Git", base: str, prefix: str, files: Disk, remove_dir: Callable[[str], object]) -> None:
    """The sweep over `git`'s worktrees laid out `<base>/<prefix>X/<side>` (each side removed, then its directory)."""
    def discard(tree: str) -> None:
        git.ok("worktree", "remove", "--force", tree, quiet=True)
        remove_dir(os.path.dirname(tree))

    sweep(git.out("worktree", "list", "--porcelain", quiet=True) or "", under(base, prefix), owner_file_alive(files),
          discard, lambda: git.ok("worktree", "prune", quiet=True))
