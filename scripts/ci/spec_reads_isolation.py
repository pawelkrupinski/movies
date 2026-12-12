# Purpose: The spec reads guard's isolated tree: every tracked file cloned (APFS copy-on-write, own inodes, so only the traced spec moves their access times) beside the checkout, entered while a spec runs
"""THE ISOLATED TREE (scripts/ci/spec_reads_guard.py): an access-time trace sees every process that opens a file, so one
run in the checkout itself would blame a spec for what a concurrent lint, script test or sbt step read (the coordinator,
2026-12-12). The guard traces in a CLONE: each tracked file clonefile()d to its own inode (6.4 s for 25,600 files, no
data copied), the clone's cwd standing for the checkout's, its test resources put ahead of the classpath's own copies, so
nothing else ever opens a path of it. Adapter (files, process): the guard's decisions are pure, this does the doing."""
import ctypes
import os
import shutil
import subprocess
from typing import List

CLONE_FAILED = "could not clone {path} (a clone needs the checkout's own volume, APFS)"


class TreeClone:
    """The isolated tree's doing: the tracked files, a scratch beside the checkout, the clone, the working directory,
    the removal."""

    def tracked(self, root: str) -> List[str]:
        """The tracked files on disk, repo-relative."""
        out = subprocess.run(["git", "ls-files", "-z"], cwd=root, capture_output=True, text=True, check=True).stdout
        return [p for p in out.split("\0") if p and os.path.isfile(os.path.join(root, p))]

    def scratch(self, root: str) -> str:
        """Where the clone goes: beside the checkout (the same volume: a clone cannot cross one)."""
        return os.path.join(os.path.dirname(os.path.abspath(root)), f".spec-reads-{os.getpid()}")

    def copy(self, root: str, dest: str, files: List[str]) -> str:
        """Each of `files` of `root` cloned to `dest`, and the checkout's `.git` pointer for `git ls-files`; "" when all
        were cloned, else why not (the first file that could not be)."""
        clonefile = ctypes.CDLL(None, use_errno=True).clonefile
        made = set()
        for f in [*files, ".git"]:
            target = os.path.join(dest, f)
            parent = os.path.dirname(target)
            if parent not in made:
                os.makedirs(parent, exist_ok=True)
                made.add(parent)
            if clonefile(os.path.join(root, f).encode(), target.encode(), 0) != 0:
                return CLONE_FAILED.format(path=f)
        return ""

    def enter(self, path: str) -> str:
        """Make `path` the working directory; the one left."""
        left = os.getcwd()
        os.chdir(path)
        return left

    def remove(self, path: str) -> None:
        shutil.rmtree(path, ignore_errors=True)
