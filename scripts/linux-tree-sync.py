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
import sys
from typing import Callable, Dict, List, Sequence, Set

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
from linux_tree_sync_values import Copy, Parent, Removal, copy_of, parent_of, removal_of  # noqa: E402
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402


def checkout_paths(files: Files, git: tool_git.Git) -> Set[str]:
    listed = git.call("ls-files", "-z", "--cached", "--others", "--exclude-standard", quiet=True)
    if listed.code != 0:
        sys.exit(f"linux-tree-sync: {git.root} is not a git checkout: {listed.stderr.strip()}")
    # strict UTF-8 as ever (the runner's replacing decode would silently skip a name it cannot read)
    return {p for p in listed.stdout_bytes.decode().split("\0") if p and files.lexists(os.path.join(git.root, p))}


def remove(files: Files, path: str) -> None:
    REMOVALS[removal_of(is_real_dir(files, path), files.lexists(path))](files, path)


def same(files: Files, source_path: str, target: str) -> bool:
    if not files.lexists(target):
        return False
    if files.is_link(source_path):
        return files.is_link(target) and files.read_link(target) == files.read_link(source_path)
    return (not files.is_link(target) and files.is_file(target) and files.size(target) == files.size(source_path)
            and files.mtime(target) == files.mtime(source_path) and files.mode(target) == files.mode(source_path))


def ensure_parent(files: Files, dest: str, relative: str) -> None:
    """The directories above DEST/relative, any file standing where one belongs removed."""
    parent = dest
    for part in relative.split("/")[:-1]:
        parent = os.path.join(parent, part)
        PARENTS[parent_of(files.lexists(parent), is_real_dir(files, parent))](files, parent)


def make_parent(files: Files, parent: str) -> None:
    files.make_directories(parent)


def replace_parent(files: Files, parent: str) -> None:
    files.remove(parent)
    files.make_directories(parent)


def copy_link(files: Files, source_path: str, target: str, dest: str, relative: str) -> bool:
    ensure_parent(files, dest, relative)
    remove(files, target)
    files.symlink(files.read_link(source_path), target)
    return True


def copy_file(files: Files, source_path: str, target: str, dest: str, relative: str) -> bool:
    ensure_parent(files, dest, relative)
    if is_real_dir(files, target):
        files.remove_tree(target)
    temporary = os.path.join(os.path.dirname(target), f".{os.path.basename(target)}.linux-tree-sync")
    files.copy_entry(source_path, temporary)
    if not files.rename(temporary, target):
        raise OSError(f"linux-tree-sync: {temporary} could not replace {target}")
    return True


def copy_one(files: Files, root: str, dest: str, relative: str) -> bool:
    source_path, target = os.path.join(root, relative), os.path.join(dest, relative)
    action = copy_of(files.is_link(source_path), same(files, source_path, target))
    return COPIERS[action](files, source_path, target, dest, relative)


COPIERS: Dict[Copy, Callable[[Files, str, str, str, str], bool]] = {
    Copy.SKIP: lambda _files, _source, _target, _dest, _relative: False, Copy.LINK: copy_link, Copy.FILE: copy_file}
PARENTS: Dict[Parent, Callable[[Files, str], None]] = {Parent.KEEP: lambda _files, _parent: None, Parent.REPLACE: replace_parent, Parent.MAKE: make_parent}
REMOVALS: Dict[Removal, Callable[[Files, str], None]] = {
    Removal.TREE: lambda files, path: files.remove_tree(path), Removal.ENTRY: lambda files, path: files.remove(path), Removal.NONE: lambda _files, _path: None}


def prune(files: Files, dest: str, keep: Set[str]) -> int:
    """Every path under DEST the checkout lacks removed, then the directories left empty (DEST/.git kept)."""
    removed = 0
    for directory, _subdirectories, names in files.walk_bottom_up(dest):
        relative_dir = relative_prefix(directory, dest)
        for name in stale_names(names, relative_dir, keep):
            files.remove(os.path.join(directory, name))
            removed += 1
        if removable_directory(directory, dest, relative_dir) and not files.list(directory):
            files.remove_tree(directory)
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


def is_real_dir(files: Files, path: str) -> bool:
    return files.is_dir(path) and not files.is_link(path)


def clear_directory(files: Files, path: str) -> None:
    for name in files.list(path):
        remove(files, os.path.join(path, name))


def empty_git_dir(files: Files, git_target: str) -> None:
    """DEST/.git as an empty real directory (the checkout's own .git is one: the dest keeps its entries out)."""
    if not is_real_dir(files, git_target):
        remove(files, git_target)
        files.make_directories(git_target)
    clear_directory(files, git_target)


def drop_git_dir(files: Files, git_target: str) -> None:
    if is_real_dir(files, git_target):
        files.remove_tree(git_target)


def main(argv: Sequence[str], files: Files, git_at: Callable[[str], tool_git.Git]) -> None:
    if len(argv) != 3:
        sys.exit("usage: linux-tree-sync.py <checkout> <dest>")
    root, dest = os.path.abspath(argv[1]), os.path.abspath(argv[2])
    paths = checkout_paths(files, git_at(root))
    files.make_directories(dest)
    git_target = os.path.join(dest, ".git")
    if files.is_dir(os.path.join(root, ".git")):
        empty_git_dir(files, git_target)
    else:
        drop_git_dir(files, git_target)
        paths.add(".git")
    copied = sum(copy_one(files, root, dest, relative) for relative in sorted(paths))
    removed = prune(files, dest, paths)
    print(f"linux-tree-sync: {dest}: {len(paths)} files, {copied} copied, {removed} removed", file=sys.stderr)


if __name__ == "__main__":
    main(sys.argv, Files.here(), lambda root: tool_git.Git.here(root, clean_env=True))
