# Purpose: Where git says a code family's renamed root went, for quality_ratchet.py's family ratchet
"""WHERE A FAMILY'S RENAMED ROOT WENT, for quality_ratchet.py's family ratchet: a family row is keyed by its root's FQN,
which git's rename detection reads through the root's source."""
from __future__ import annotations

from typing import List, Optional

from ratchets import baseline_ratchet
import tool_git  # scripts/lib and the library: on the path by the importer's trailers


def fqn_of(path: str) -> Optional[str]:
    """The FQN a Scala source's path names: its directories below `scala/` and its file name (`a/src/main/scala/tools/
    Fetch.scala` -> `tools.Fetch`); None for a path that is no Scala source under a `scala/` directory."""
    head, sep, tail = path.rpartition("/scala/")
    return tail[:-len(".scala")].replace("/", ".") if sep and head and tail.endswith(".scala") else None


class RootRenames:
    """Where git's rename detection says a family's ROOT went (the owner, 2026-12-15: families reshape, roots get renamed): a
    root FQN is read as its source `*/scala/<package path>/<Name>.scala`; a root whose source is gone from the tree is followed
    from the commit that deleted it by git's renames (baseline_ratchet.Renames), and the source it landed in names the new FQN.
    A root still in its source stays itself; one declared in a source of another name, or deleted with no rename, has no
    target. A path key (no family's) is followed as a path."""

    def __init__(self) -> None:
        self.paths = baseline_ratchet.Renames()

    def follow(self, key: str) -> Optional[str]:
        return self.paths.follow(key) if "/" in key else self.root(key)

    def root(self, key: str) -> Optional[str]:
        """Read: the root's source in the tree, the one git last deleted and where git renamed that; then decide (landed_root)."""
        pattern = f"*/scala/{key.replace('.', '/')}.scala"
        git = tool_git.Git.here()
        in_tree = git.text("ls-files", "--", pattern).split()
        deleted = git.text("log", "-1", "--no-renames", "--diff-filter=D", "--format=", "--name-only", "--", pattern).split()
        return landed_root(key, in_tree, [self.paths.follow(path) for path in deleted[:1]])


def landed_root(key: str, in_tree: List[str], landed: List[Optional[str]]) -> Optional[str]:
    """Where the root `key` is now: itself while its source is in the tree, else the FQN of the source git renamed its
    deleted one to; None when it was deleted with no rename."""
    if in_tree:
        return key
    return next((fqn_of(path) for path in landed if path), None)
