"""The files: the one place the applier writes the textfile metric and asks about the switch lock.

A part of nix/files/nixos-auto-apply.py, which carries the argument for all of it (the header there).
"""
from __future__ import annotations
import fcntl
import os
import pathlib
import tempfile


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
