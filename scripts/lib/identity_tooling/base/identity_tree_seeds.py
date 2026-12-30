"""THE NEAREST COMPILED TREE (scripts/lib; scripts/identity-tools's identity_seed_distance and identity_nearest_compiled): a
fresh worktree has nothing compiled, and seeded from the nearest compiled code (APFS clones, no copy) a new ref compiled
only what it changed instead of all 1,766 sources (108 s idle and ~10 min with five agents compiling beside it,
2026-10-15).

  seeds.distance(tree, sha) -> the source files the compiled <tree> differs from <sha> by (this checkout: its HEAD's);
                               None for a commit this clone lacks (another clone's tree): never a failed diff read as none
  seeds.nearest(sha, target) -> for a variant tree of <sha> (other tool files), the ref's own tree; else this checkout,
                               or one of the cache's most recently compiled refs, whichever differs from
                               <sha> by the fewest source files; "" when none is compiled
  classpath_lock(tree)      -> the name of the lock a tree's compile holds"""
from __future__ import annotations

import hashlib
import os
from typing import Iterable, List, Optional, Tuple

from identity_tooling.base.identity_context import Context
from governor.jvm_gate import lock_busy

# every module's sources (a module added later is never forgotten: base and http were, 2026-12-30), every sbt file, the build definition
COMPILED_PATHS = (":(glob)*/src/**", ":(glob)*.sbt", "project")
SOURCES = ":(glob)*/src/**"
CLASSPATH = os.path.join("target", "identity-tools", "classpath")


def classpath_lock(tree: str) -> str:
    return "classpath-" + hashlib.sha1(tree.encode()).hexdigest()[:12]


def closest(measured: Iterable[Tuple[str, Optional[int]]]) -> str:
    """The tree of the fewest differing files (the first of a tie); "" when none has a distance (None: a commit this
    clone lacks)."""
    known = [(tree, n) for tree, n in measured if n is not None]
    return min(known, key=lambda pair: pair[1])[0] if known else ""


class Seeds:
    def __init__(self, ctx: Context) -> None:
        self.ctx = ctx

    def origin(self, tree: str) -> str:
        """The commit a compiled <tree> was built from (this checkout: its HEAD), "" when this clone lacks it."""
        git = self.ctx.git()
        origin = git.line("rev-parse", "HEAD") if tree == self.ctx.repo else os.path.basename(tree)
        return origin if origin and git.ok("cat-file", "-e", f"{origin}^{{commit}}", quiet=True) else ""

    def modules_losing_sources(self, tree: str, sha: str) -> List[str]:
        """The modules with a source file the compiled <tree> has and <sha> lacks (deleted, moved, renamed): their classes
        hold products of sources that are gone, which a seeded compile can keep shadowing the ref's own (2026-12-30: http's
        clients/tools classes, moved to http/src/fixtures, failed the worker compile): they are not lent."""
        origin = self.origin(tree)
        out = self.ctx.git().out("diff", "--name-only", "--no-renames", "--diff-filter=D", origin, sha, "--", SOURCES,
                                 quiet=True) if origin else None
        return sorted({line.split("/")[0] for line in (out or "").splitlines() if line})

    def distance(self, tree: str, sha: str) -> Optional[int]:
        git = self.ctx.git()
        origin = self.origin(tree)
        if not origin:
            return None
        out = git.out("diff", "--name-only", origin, sha, "--", *COMPILED_PATHS, quiet=True)
        return None if out is None else len(out.strip("\n").splitlines()) if out.strip("\n") else 0

    def candidates(self) -> List[str]:
        files = self.ctx.files
        found = [self.ctx.repo] if files.is_dir(os.path.join(self.ctx.repo, "worker", "target")) else []
        refs = os.path.join(self.ctx.cache, "refs")
        named = [name for name in (files.list(refs) if files.is_dir(refs) else []) if not name.startswith(".")]
        kept = [path for path in (os.path.join(refs, name, CLASSPATH) for name in named) if files.exists(path)]
        kept.sort(key=files.mtime, reverse=True)
        limit = int(self.ctx.env.get("KINOWO_IDENTITY_SEED_CANDIDATES") or 40)
        return found + [os.path.dirname(os.path.dirname(os.path.dirname(path))) for path in kept[:limit]]

    def compiling(self, tree: str) -> bool:
        """A tree compiling now (its classpath lock is held) may hold half-written classes; a lock given back holds no
        pid, and only one with a pid in is asked."""
        lock = os.path.join(self.ctx.cache, "locks", classpath_lock(tree) + ".flock")
        files = self.ctx.files
        return files.is_file(lock) and files.size(lock) > 0 and lock_busy(lock)

    def nearest(self, sha: str, target: str = "") -> str:
        own = os.path.join(self.ctx.cache, "refs", sha)
        if target and target != own:
            # a variant of the ref: its own tree is 0 files apart, laid out before any variant (Trees.claimed), and its
            # build definition's classes are the ref's -- where any other tree's sbt made the old ref recompile its build
            # definition, which needs the Scala 2.12 bridge's sources (offline in main.yml's old-ref compile: Main #3325).
            # Not nearest's pick: it wants a kept classpath, which that job deletes first.
            return own
        measured = ((tree, self.distance(tree, sha)) for tree in self.candidates()
                    if os.path.basename(tree) != sha and not self.compiling(tree))
        return closest(measured)
