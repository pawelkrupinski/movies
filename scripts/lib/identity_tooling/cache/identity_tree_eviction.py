"""THE REF TREES' CACHE KEPT TO A BUDGET (scripts/lib; refs/<sha> of identity_trees.py): a laid-out tree is a built git
ref (~740 MB, 43k files), and nothing removed one until 2026-12-06, when 872 of them (~600 GB) had filled the disk. After
each layout the least recently USED trees go, until at most KINOWO_IDENTITY_TREE_KEEP (24) remain, and one used within KINOWO_IDENTITY_TREE_GRACE_SECONDS (3600) is spared.

A keep-N, not a size cap: trees are alike in size, so N is a size cap without walking 43k files a tree to measure it.

  to_evict(trees, in_use, built, keep, now, grace)   PURE: the names to remove, least recently used first
  TreeEviction.at(cache, files, env) / TreeEviction(files, locks, refs, keep, grace, clock)
    .use(name)     this process uses the tree for as long as it runs: a `use-<name>-<pid>` lock the kernel frees when
                   the process ends, and the tree's `.last-used` marker touched
    .borrow(tree)  the same for a tree only READ (a seed a layout clones from): False when it is already gone
    .evict(built)  the trees to_evict names, each moved aside whole, checked once more for a user, then removed

Never removed: a half (`<name>.part`, a layout or an eviction under way), the tree just built, a tree some process
`use`s, and one used within the grace (a shell caller of `identity-tools tree` uses the path after the process ended)."""
from __future__ import annotations

import os
import re
from dataclasses import dataclass
from typing import AbstractSet, List, Mapping, Sequence, Set, Tuple

from seams.tool_clock import Clock, SystemClock
from seams.tool_files import Files
from seams.tool_locks import KernelLockFiles, Locks
from processes import machine

LAST_USED = ".last-used"
USE_LOCK = re.compile(r"use-(.+)-\d+")
LOCKS = "locks"
KEEP = ("KINOWO_IDENTITY_TREE_KEEP", 24)
GRACE = ("KINOWO_IDENTITY_TREE_GRACE_SECONDS", 3600)
HALF = (".part", )


@dataclass(frozen=True)
class CachedTree:
    name: str
    last_used: float


def is_tree(name: str) -> bool:
    return not name.endswith(HALF) and ".tar-" not in name


def budget(env: Mapping[str, str]) -> Tuple[int, int]:
    """(trees kept, grace in seconds), from the environment."""
    return int(env.get(KEEP[0]) or KEEP[1]), int(env.get(GRACE[0]) or GRACE[1])


def to_evict(trees: Sequence[CachedTree], in_use: AbstractSet[str], built: str, keep: int, now: float,
             grace: int) -> List[str]:
    whole = [t for t in trees if is_tree(t.name)]
    protected = {t.name for t in whole if t.name == built or t.name in in_use or now - t.last_used < grace}
    oldest_first = sorted((t for t in whole if t.name not in protected), key=lambda t: (t.last_used, t.name))
    return [t.name for t in oldest_first[:max(0, len(whole) - keep)]]


class TreeEviction:
    def __init__(self, files: Files, locks: Locks, refs: str, keep: int, grace: int, clock: Clock) -> None:
        self.files, self.locks, self.refs, self.keep, self.grace, self.clock = files, locks, refs, keep, grace, clock
        self.own: Set[str] = set()

    @staticmethod
    def at(cache: str, files: Files, env: Mapping[str, str]) -> "TreeEviction":
        """The cache's own: its use locks beside the other locks, the budget from the environment, the real clock."""
        locks = Locks(KernelLockFiles.at(os.path.join(cache, LOCKS)))
        keep, grace = budget(env)
        return TreeEviction(files, locks, os.path.join(cache, "refs"), keep, grace, SystemClock())

    def use(self, name: str) -> None:
        self.own.add(name)
        self.locks.take(f"use-{name}-{machine.own_pid()}")
        self.files.write_text(self.files.path(self.refs, name, LAST_USED), "")

    def borrow(self, tree: str) -> bool:
        """<tree> held for this process, or False when it is gone. The lock goes first, then the look: an eviction that
        decided before the lock moved the tree aside (nothing left to read, said here) or sees the lock when it checks
        once more and puts it back. A path outside the cache (this checkout) is nobody's to evict."""
        name = os.path.basename(tree)
        if self.files.path(self.refs, name) != tree:
            return True
        self.own.add(name)
        self.locks.take(f"use-{name}-{machine.own_pid()}")
        if not self.files.is_dir(tree):
            return False
        self.files.write_text(self.files.path(tree, LAST_USED), "")
        return True

    def evict(self, built: str) -> List[str]:
        now = self.clock.wall()
        trees = self.cached()
        gone = to_evict(trees, self.users(), built, self.keep, now, self.grace)
        return [name for name in gone if self.remove(name)]

    def cached(self) -> List[CachedTree]:
        names = [n for n in self.files.list(self.refs) if self.files.is_dir(self.files.path(self.refs, n))]
        return [CachedTree(n, self.last_used(n)) for n in names if is_tree(n)]

    def last_used(self, name: str) -> float:
        marker = self.files.path(self.refs, name, LAST_USED)
        return self.files.mtime(marker) if self.files.exists(marker) else 0.0  # a tree from before the marker: oldest

    def users(self) -> Set[str]:
        """The trees this process uses, and those another process holds a use lock of (`use-<tree>-<pid>`)."""
        held = (USE_LOCK.fullmatch(n[:-len(".flock")]) for n in self.lock_names())
        return self.own | {m.group(1) for m in held if m and self.locks.busy(m.group(0))}

    def lock_names(self) -> List[str]:
        directory = self.files.path(self.refs, "..", LOCKS)
        return self.files.list(directory, ".flock") if self.files.is_dir(directory) else []

    def remove(self, name: str) -> bool:
        """Moved aside whole, then checked for a user once more (one that took its lock after the decision): its tree goes
        back. Else removed, and its use locks, which no process holds, with it."""
        tree = self.files.path(self.refs, name)
        aside = f"{tree}.evicting.part"
        if not self.files.rename(tree, aside):
            return False
        if name in self.users():
            self.files.rename(aside, tree)
            return False
        self.files.remove_tree(aside)
        for lock in self.lock_names():
            used = USE_LOCK.fullmatch(lock[:-len(".flock")])
            if used and used.group(1) == name:
                self.files.remove(self.files.path(self.refs, "..", LOCKS, lock))
        return True
