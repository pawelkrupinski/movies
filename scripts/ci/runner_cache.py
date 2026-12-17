#!/usr/bin/env python3
"""A runner-local mirror of actions/cache entries, for the self-hosted runners on ci-runner.

WHY: on ci-runner every landing check restored the same ~580 MB sbt dependency cache and ~260 MB build cache from
GitHub's cache service at 12-19 MB/s -- 57 of the ~67 s `setup-sbt-build` took (precommit-check run 44045907609,
2026-11-17). The host keeps a directory across jobs (`MOVIES_RUNNER_CACHE`, movies-runners.nix in bitcashier infra);
this mirrors there each entry a job restored, so the next job reads it off the local disk.

WHY IT CANNOT MAKE A CHECK PASS WRONGLY: it mirrors ENTRIES, not live directories. GitHub still decides which entry a
job gets (.github/actions/cache-restore asks it with `lookup-only` first), and an entry's key names an immutable
snapshot (only main saves, CacheSavePolicySpec; GitHub never overwrites a key). So a job extracts, into its own fresh
workspace, the very files the network restore would have given it: nothing is shared live between jobs, target/ stays
per job, and zinc sees exactly what it sees today -- the stale-zinc and stale-TASTy guards (sbt-invalidate-exporters,
the sbt guard) run after either restore alike.

WHY CONCURRENT JOBS CANNOT CORRUPT IT: an entry is written to a temporary name in the same directory and renamed into
place (atomic; two writers of one key write the same files, the later rename wins), and is never modified after.
Readers only read. A missing, unreadable or corrupt entry (zstd's frame checksum) is a miss: the job falls back to
the network restore, after removing whatever a failed extraction left.

  runner_cache.py dir                                     # prints the usable mirror directory, or nothing
  runner_cache.py restore --key K --paths P [--root /]    # exit 0 restored, 1 miss
  runner_cache.py save    --key K --paths P [--root /]    # mirrors what P holds now under K (exit 0 always)

P is actions/cache's `path` input: one pattern a line, `~` for $HOME, `!` to exclude, relative to the workspace (the
current directory). The host ages entries out (systemd-tmpfiles); a hit refreshes the entry's mtime.
"""
import argparse
import enum
import hashlib
import os
import sys
from fnmatch import fnmatchcase
from typing import Callable, Iterable, List, Mapping, Optional, Protocol, Set, Tuple
import ci_machine  # noqa: E402

ENTRY_SUFFIX = ".tar.zst"


class Extraction(enum.Enum):
    MISSING = "no entry"
    FAILED = "unreadable or corrupt entry"
    EXTRACTED = "restored"


class Mirror(Protocol):
    """What the cache asks of the disk and of tar | zstd: `Disk` answers from the machine, a unit test's from a table."""

    def writable_directory(self, directory: str) -> bool: ...

    def has_tool(self, name: str) -> bool: ...

    def exists(self, path: str) -> bool: ...

    def glob(self, pattern: str) -> List[str]: ...

    def is_tree(self, path: str) -> bool: ...

    def children(self, directory: str) -> List[Tuple[str, bool]]: ...

    def write_archive(self, members: List[str], root: str, target: str) -> bool: ...

    def extract(self, source: str, root: str) -> Extraction: ...

    def remove(self, path: str) -> None: ...

    def touch(self, path: str) -> None: ...


def mirror_dir(env: Mapping[str, str], mirror: Mirror) -> Optional[str]:
    """The mirror directory from MOVIES_RUNNER_CACHE when it exists and this job may write it, else None."""
    directory = env.get("MOVIES_RUNNER_CACHE", "")
    if not directory or not mirror.writable_directory(directory):
        return None
    if not (mirror.has_tool("zstd") and mirror.has_tool("tar")):
        return None
    return directory


def parse_patterns(paths_text: str) -> Tuple[List[str], List[str]]:
    """(include patterns, exclude patterns), absolute, from actions/cache's multi-line `path` input."""
    includes: List[str] = []
    excludes: List[str] = []
    for raw in paths_text.splitlines():
        line = raw.strip()
        if not line:
            continue
        negated = line.startswith("!")
        if negated:
            line = line[1:]
        if line.startswith("~"):
            line = os.path.expanduser("~") + line[1:]
        line = os.path.normpath(os.path.join(os.getcwd(), line))
        (excludes if negated else includes).append(line)
    return includes, excludes


def entry_path(directory: str, key: str, paths_text: str) -> str:
    """The entry's file: the key (readable) plus a digest of the key, the resolved patterns and the workspace, since an
    entry restores to absolute paths and actions/cache's own version also covers the path list."""
    includes, excludes = parse_patterns(paths_text)
    digest = hashlib.sha256("\n".join([key, os.getcwd()] + includes + ["!"] + excludes).encode()).hexdigest()[:16]
    readable = "".join(c if c.isalnum() or c in "-_." else "_" for c in key)[:150]
    return os.path.join(directory, f"{readable}-{digest}{ENTRY_SUFFIX}")


def _excluded(path: str, excludes: Iterable[str]) -> bool:
    # actions/cache's globs: `*` never crosses a `/`; fnmatch's does, so compare component counts as well.
    depth = path.count("/")
    return any(pattern.count("/") == depth and fnmatchcase(path, pattern) for pattern in excludes)


def included_under(top: str, children: Callable[[str], List[Tuple[str, bool]]], excludes: List[str]) -> Set[str]:
    """Every entry under directory `top` that is not excluded, an excluded directory not entered; `children` lists one."""
    found: Set[str] = set()
    todo = [top]
    while todo:
        for path, descend in children(todo.pop()):
            if _excluded(path, excludes):
                continue
            found.add(path)
            if descend:
                todo.append(path)
    return found


def collect(paths_text: str, mirror: Mirror) -> Tuple[List[str], List[str]]:
    """Every directory, file and symlink the patterns cover, excluded entries dropped, sorted."""
    includes, excludes = parse_patterns(paths_text)
    found: Set[str] = set()
    for top in (t for pattern in includes for t in mirror.glob(pattern) if not _excluded(t, excludes)):
        found.add(top)
        if mirror.is_tree(top):
            found |= included_under(top, mirror.children, excludes)
    return sorted(found), includes


def save(directory: str, key: str, paths_text: str, root: str, mirror: Mirror) -> str:
    target = entry_path(directory, key, paths_text)
    if mirror.exists(target):
        return "present"
    members, _ = collect(paths_text, mirror)
    if not members:
        return "empty"
    return "saved" if mirror.write_archive(members, root, target) else "failed"


def _remove_restored(paths_text: str, mirror: Mirror) -> None:
    includes, _ = parse_patterns(paths_text)
    for pattern in includes:
        for path in mirror.glob(pattern):
            mirror.remove(path)


def restore(directory: str, key: str, paths_text: str, root: str, mirror: Mirror) -> bool:
    source = entry_path(directory, key, paths_text)
    extraction = mirror.extract(source, root)
    if extraction is Extraction.FAILED:
        _remove_restored(paths_text, mirror)
    if extraction is not Extraction.EXTRACTED:
        return False
    mirror.touch(source)  # the host ages entries out by mtime: a used one stays
    return True


def extraction_of(statuses: List[int]) -> Extraction:
    """What the `zstd | tar` pipeline's exit statuses say of an entry: any failure is a corrupt one."""
    return Extraction.FAILED if any(statuses) else Extraction.EXTRACTED


class Disk:
    """The machine's answers (the leaf: each method one effect, no decision beyond "it could not be read")."""

    def writable_directory(self, directory: str) -> bool:
        return ci_machine.is_writable_directory(directory)

    def has_tool(self, name: str) -> bool:
        return ci_machine.which(name) is not None

    def exists(self, path: str) -> bool:
        return ci_machine.exists(path)

    def glob(self, pattern: str) -> List[str]:
        return ci_machine.glob(pattern)

    def is_tree(self, path: str) -> bool:
        return ci_machine.is_directory(path) and not ci_machine.is_link(path)

    def children(self, directory: str) -> List[Tuple[str, bool]]:
        """(path, whether to descend: a directory, not a symlink to one) of every entry of `directory`; none where it
        cannot be listed (os.walk's own way with an unreadable directory)."""
        return [self.entry(os.path.join(directory, name)) for name in self.names(directory)]

    def entry(self, path: str) -> Tuple[str, bool]:
        return path, self.is_tree(path)

    def names(self, directory: str) -> List[str]:
        try:
            return ci_machine.list_directory(directory)
        except OSError:
            return []

    def write_archive(self, members: List[str], root: str, target: str) -> bool:
        """The members of `root` as a zstd tar written under a scratch directory beside `target` and renamed into place."""
        scratch = ci_machine.make_scratch_directory(".writing-", os.path.dirname(target))
        try:
            archive = os.path.join(scratch, "entry" + ENTRY_SUFFIX)
            packed = self.pack(members, root, scratch, archive)
            if packed:
                ci_machine.set_mode(archive, 0o644)
                ci_machine.replace(archive, target)
            return packed
        finally:
            ci_machine.remove_tree(scratch)

    def pack(self, members: List[str], root: str, scratch: str, out_path: str) -> bool:
        listing = os.path.join(scratch, "members")
        ci_machine.write_bytes(listing, b"\0".join(os.path.relpath(m, root).encode() for m in members) + b"\0")
        statuses = ci_machine.run_pipeline([["tar", "-C", root, "--null", "--no-recursion", "-T", listing, "-cf", "-"],
                                            ["zstd", "-q", "-T0", "-3", "-c"]], stdout_path=out_path)
        return not any(statuses)

    def extract(self, source: str, root: str) -> Extraction:
        try:
            statuses = ci_machine.run_pipeline([["zstd", "-q", "-d", "-c"], ["tar", "-C", root, "-xf", "-"]],
                                               stdin_path=source)
        except OSError:
            return Extraction.MISSING
        return extraction_of(statuses)

    def remove(self, path: str) -> None:
        """A restored path gone, whatever it is: a directory tree, or a file or link (one already gone is no matter)."""
        if self.is_tree(path):
            ci_machine.remove_tree(path)
        else:
            self.unlink(path)

    def unlink(self, path: str) -> None:
        try:
            ci_machine.remove(path)
        except OSError:
            pass

    def touch(self, path: str) -> None:
        try:
            ci_machine.touch(path)
        except OSError:
            pass


DOCSTRING = __doc__ or ""  # None under python -OO


def _parse_args(argv: Optional[List[str]]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    parser.add_argument("command", choices=["dir", "restore", "save"])
    parser.add_argument("--key", default="")
    parser.add_argument("--paths", default="")
    parser.add_argument("--root", default="/")
    return parser.parse_args(argv)


def _run(args: argparse.Namespace, directory: str, mirror: Mirror) -> int:
    """`restore` or `save` against the mirror at `directory`: the entry's state said, restore's exit 1 on a miss."""
    if args.command == "restore":
        restored = restore(directory, args.key, args.paths, args.root, mirror)
        print(f"runner-cache {'hit' if restored else 'miss'} {args.key}")
        return 0 if restored else 1
    print(f"runner-cache {save(directory, args.key, args.paths, args.root, mirror)} {args.key}")
    return 0


def main(argv: Optional[List[str]] = None) -> int:
    args = _parse_args(argv)
    mirror = Disk()
    directory = mirror_dir(ci_machine.environment(), mirror)
    if args.command == "dir":
        print(directory or "")
        return 0
    if directory is None or not args.key or not args.paths.strip():
        return 1 if args.command == "restore" else 0
    return _run(args, directory, mirror)


if __name__ == "__main__":
    sys.exit(main())
