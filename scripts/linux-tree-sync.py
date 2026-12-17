#!/usr/bin/env python3
"""Copy a checkout's files (tracked and untracked, never ignored) into DEST, and keep DEST in step with it.

    python3 scripts/linux-tree-sync.py <checkout> <dest>

WHY. `run-script-tests --linux` mounted each checkout into its container. Rancher Desktop's VM shares the Mac's home
over virtiofs, and the VM process holds a host descriptor for every file and directory the guest kernel has cached --
which it keeps until memory pressure or `drop_caches`, even after the directory is deleted. A worktree's tree is ~25k
files and directories: 25 agent worktrees running --linux in a day held ~200k descriptors, and on 2026-11-20 the Mac's
system-wide table (kern.maxfiles 491,520) overflowed, ENFILE for every process. The container now mounts one of a few
fixed copies under ~/.cache/movies-linux-tree instead, so the VM only ever sees those trees, however many worktrees run.

A file whose size, mtime and mode match is left alone (the same inode, nothing new for the VM to cache); any other is
copied beside itself and renamed over. A path DEST has and the checkout does not is removed, then every directory left
empty. The checkout's `.git` comes across as it is in a worktree (the file naming the git dir) and as an empty directory
in a main checkout: the container mounts the git dir's snapshot there.
"""
import os
import shutil
import stat
import subprocess
import sys
from typing import Callable, Dict, List, Sequence, Set

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from linux_tree_sync_values import Copy, Parent, Removal, copy_of, parent_of, removal_of  # noqa: E402


def checkout_paths(root: str) -> Set[str]:
    listed = subprocess.run(["git", "-C", root, "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
                            capture_output=True, env={k: v for k, v in os.environ.items() if not k.startswith("GIT_")})
    if listed.returncode != 0:
        sys.exit(f"linux-tree-sync: {root} is not a git checkout: {listed.stderr.decode(errors='replace').strip()}")
    return {p for p in listed.stdout.decode().split("\0") if p and os.path.lexists(os.path.join(root, p))}


def remove(path: str) -> None:
    REMOVALS[removal_of(is_real_dir(path), os.path.lexists(path))](path)


def same(source_path: str, source: os.stat_result, target: str) -> bool:
    try:
        t = os.lstat(target)
    except FileNotFoundError:
        return False
    if stat.S_ISLNK(source.st_mode):
        return stat.S_ISLNK(t.st_mode) and os.readlink(target) == os.readlink(source_path)
    return (stat.S_ISREG(t.st_mode) and t.st_size == source.st_size and t.st_mtime_ns == source.st_mtime_ns
            and stat.S_IMODE(t.st_mode) == stat.S_IMODE(source.st_mode))


def ensure_parent(dest: str, relative: str) -> None:
    """The directories above DEST/relative, any file standing where one belongs removed."""
    parent = dest
    for part in relative.split("/")[:-1]:
        parent = os.path.join(parent, part)
        PARENTS[parent_of(os.path.lexists(parent), is_real_dir(parent))](parent)


def make_parent(parent: str) -> None:
    os.mkdir(parent)


def replace_parent(parent: str) -> None:
    os.unlink(parent)
    os.mkdir(parent)


def copy_link(source_path: str, target: str, dest: str, relative: str) -> bool:
    ensure_parent(dest, relative)
    remove(target)
    os.symlink(os.readlink(source_path), target)
    return True


def copy_file(source_path: str, target: str, dest: str, relative: str) -> bool:
    ensure_parent(dest, relative)
    if is_real_dir(target):
        shutil.rmtree(target)
    temporary = os.path.join(os.path.dirname(target), f".{os.path.basename(target)}.linux-tree-sync")
    shutil.copy2(source_path, temporary, follow_symlinks=False)
    os.replace(temporary, target)
    return True


def copy_one(root: str, dest: str, relative: str) -> bool:
    source_path, target = os.path.join(root, relative), os.path.join(dest, relative)
    source = os.lstat(source_path)
    action = copy_of(stat.S_ISLNK(source.st_mode), same(source_path, source, target))
    return COPIERS[action](source_path, target, dest, relative)


COPIERS: Dict[Copy, Callable[[str, str, str, str], bool]] = {Copy.SKIP: lambda _source, _target, _dest, _relative: False, Copy.LINK: copy_link, Copy.FILE: copy_file}
PARENTS: Dict[Parent, Callable[[str], None]] = {Parent.KEEP: lambda _parent: None, Parent.REPLACE: replace_parent, Parent.MAKE: make_parent}
REMOVALS: Dict[Removal, Callable[[str], None]] = {Removal.TREE: shutil.rmtree, Removal.ENTRY: os.unlink, Removal.NONE: lambda _path: None}


def prune(dest: str, keep: Set[str]) -> int:
    """Every path under DEST the checkout lacks removed, then the directories left empty (DEST/.git kept)."""
    removed = 0
    for directory, subdirectories, names in os.walk(dest, topdown=False):
        relative_dir = relative_prefix(directory, dest)
        links = [d for d in subdirectories if os.path.islink(os.path.join(directory, d))]
        for name in stale_names(names + links, relative_dir, keep):
            os.unlink(os.path.join(directory, name))
            removed += 1
        if removable_directory(directory, dest, relative_dir) and not os.listdir(directory):
            os.rmdir(directory)
    return removed


def relative_prefix(directory: str, dest: str) -> str:
    """The directory's path under DEST with a trailing slash, "" for DEST itself."""
    relative = os.path.relpath(directory, dest)
    return "" if relative == "." else relative + "/"


def stale_names(names: List[str], relative_dir: str, keep: Set[str]) -> List[str]:
    """The names the checkout lacks."""
    return [name for name in names if relative_dir + name not in keep]


def removable_directory(directory: str, dest: str, relative_dir: str) -> bool:
    """Whether an empty directory goes: any but DEST and DEST/.git."""
    return directory != dest and relative_dir != ".git/"


def is_real_dir(path: str) -> bool:
    return os.path.isdir(path) and not os.path.islink(path)


def clear_directory(path: str) -> None:
    for name in os.listdir(path):
        remove(os.path.join(path, name))


def empty_git_dir(git_target: str) -> None:
    """DEST/.git as an empty real directory (the checkout's own .git is one: the dest keeps its entries out)."""
    if not is_real_dir(git_target):
        remove(git_target)
        os.mkdir(git_target)
    clear_directory(git_target)


def drop_git_dir(git_target: str) -> None:
    if is_real_dir(git_target):
        shutil.rmtree(git_target)


def main(argv: Sequence[str]) -> None:
    if len(argv) != 3:
        sys.exit("usage: linux-tree-sync.py <checkout> <dest>")
    root, dest = os.path.abspath(argv[1]), os.path.abspath(argv[2])
    paths = checkout_paths(root)
    os.makedirs(dest, exist_ok=True)
    git_target = os.path.join(dest, ".git")
    if os.path.isdir(os.path.join(root, ".git")):
        empty_git_dir(git_target)
    else:
        drop_git_dir(git_target)
        paths.add(".git")
    copied = sum(copy_one(root, dest, relative) for relative in sorted(paths))
    removed = prune(dest, paths)
    print(f"linux-tree-sync: {dest}: {len(paths)} files, {copied} copied, {removed} removed", file=sys.stderr)


if __name__ == "__main__":
    main(sys.argv)
