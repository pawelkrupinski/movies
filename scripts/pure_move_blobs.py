"""THE PURE MOVE CHECK'S BLOB CONTENTS (scripts/pure_move_git.py): `rev:path` at a time through ONE `git cat-file --batch`
(hundreds of files in a second), the leaf the check's decisions read file contents through (CLAUDE.md, "Side effects live
at the leaves"). `BlobSource` is the seam: `CatFileBlobs` is the real one, a process it starts on the first read;
`InMemoryBlobs` holds the contents in a dict for unit tests. Stdlib only, beside pure_move_check.py."""
from __future__ import annotations

import subprocess
from typing import Mapping, Optional, Protocol


class BlobSource(Protocol):
    def get(self, rev: str, path: str) -> Optional[bytes]: ...


class InMemoryBlobs:
    """A BlobSource over `{"rev:path": contents}`: what is not there is missing, as in a repository."""

    def __init__(self, blobs: Mapping[str, bytes]) -> None:
        self.blobs = dict(blobs)

    def get(self, rev: str, path: str) -> Optional[bytes]:
        return self.blobs.get(f"{rev}:{path}")


class CatFileBlobs:
    """The real BlobSource: the repository of this process's working directory, its one `git cat-file --batch` started on
    the first read and left to end with this process."""

    def __init__(self) -> None:
        self.proc: Optional["subprocess.Popen[bytes]"] = None

    def _process(self) -> "subprocess.Popen[bytes]":
        if self.proc is None:
            self.proc = subprocess.Popen(["git", "cat-file", "--batch"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        return self.proc

    def get(self, rev: str, path: str) -> Optional[bytes]:
        proc = self._process()
        assert proc.stdin is not None and proc.stdout is not None
        proc.stdin.write(f"{rev}:{path}".encode() + b"\n")
        proc.stdin.flush()
        header = proc.stdout.readline().decode().split()
        if len(header) < 3 or header[1] == "missing":
            return None
        body = proc.stdout.read(int(header[2]))
        proc.stdout.read(1)
        return body

