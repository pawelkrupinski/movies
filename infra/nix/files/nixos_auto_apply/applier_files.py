"""The files: the one place the applier writes the textfile metric, takes the pass lock and asks about the switch lock.

A part of nix/files/nixos-auto-apply.py, which carries the argument for all of it (the header there).
"""
from __future__ import annotations
import contextlib
import fcntl
import os
import pathlib
import tempfile
from typing import Generator


def write_atomically(path: pathlib.Path, text: str) -> None:
    """Write `text` to `path` whole or not at all, because node_exporter reads the file whenever it likes.

    A partially written textfile is not ignored by node_exporter -- it is parsed, and a
    truncated final line makes the whole file fail to parse, which drops EVERY series in it.
    Rename is the only way to publish a set of numbers that were all true at one moment.
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    handle = tempfile.NamedTemporaryFile("w", dir=str(path.parent), prefix=path.name + ".", delete=False)
    try:
        handle.write(text)
        handle.flush()
        os.fsync(handle.fileno())
        handle.close()
        os.chmod(handle.name, 0o644)
        os.replace(handle.name, path)
    except BaseException:
        handle.close()
        pathlib.Path(handle.name).unlink(missing_ok=True)
        raise


def lock_is_held(lock: pathlib.Path) -> bool:
    """Whether another process holds the flock on `lock` right now (the file must exist)."""
    with open(lock) as handle:
        try:
            fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return True
        fcntl.flock(handle, fcntl.LOCK_UN)
    return False


@contextlib.contextmanager
def pass_lock(lock: pathlib.Path) -> Generator[bool]:
    """Take the pass's flock on `lock` (made if absent) without waiting: yields whether this process now holds it, and
    stamps the file's mtime when it does (how long a holder has held it is read from that). The kernel releases it when
    the block ends or the holder dies, so there is no stale lock."""
    lock.parent.mkdir(parents=True, exist_ok=True)
    with open(lock, "a+") as handle:
        try:
            fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            yield False
            return
        os.utime(lock, None)
        try:
            yield True
        finally:
            fcntl.flock(handle, fcntl.LOCK_UN)


def seconds_since_modified(path: pathlib.Path, now: float) -> int:
    """How long ago `path` was last modified, as of `now`."""
    return int(now - path.stat().st_mtime)
