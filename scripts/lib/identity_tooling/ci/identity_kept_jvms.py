"""The kept JVMs of the identity tools in Python (identity-what-if's and identity-slice's): each a JVM started once and
asked again over a unix socket, its files `<key>.pid`, `.sock`, `.tree`, `.log`, `.keeper.log` in one directory of the
shared cache -- and the file and process helpers their callers share. What starts a kept JVM and holds its JVM slot is
scripts/identity-tools's (identity_kept_jvm_start, identity_kept_jvm_keep), through scripts/lib/processes/tool_shell.py.

  KeptJvmFiles(runner, env, log, directory, pattern)  the directory's JVMs, each told by `pattern` in its command line
  read(files, path), remove(files, *paths), is_socket(files, path), alive(pid), tail_to_stderr(files, path, n)"""
from __future__ import annotations

import os
import re
import signal
import sys
from typing import Callable, Mapping, Optional, Sequence

import tool_process
from seams.tool_files import Files


def read(files: Files, path: str) -> str:
    """`$(cat path 2>/dev/null)`."""
    try:
        return files.read_text(path).rstrip("\n")
    except OSError:
        return ""


def remove(files: Files, *paths: str) -> None:
    for path in paths:
        try:
            files.remove(path, missing_ok=False)
        except OSError:
            pass


def is_socket(files: Files, path: str) -> bool:
    return files.is_socket(path)


def pid_number(pid: str) -> Optional[int]:
    """The process number a pid file's text names: ASCII digits only, else None."""
    return int(pid) if pid.isascii() and pid.isdigit() else None


def alive(pid: str) -> bool:
    """`kill -0 <pid>`: a number naming a process this user may signal."""
    number = pid_number(pid)
    return number is not None and _signalable(number)


def _signalable(number: int) -> bool:
    try:
        os.kill(number, 0)
    except (OSError, OverflowError):
        return False
    return True


def tail_to_stderr(files: Files, path: str, n: int) -> None:
    """`tail -<n> <path> >&2`."""
    try:
        text = files.read_text(path, errors="replace")
    except OSError:
        return
    sys.stderr.write(last_lines(text, n))
    sys.stderr.flush()


def last_lines(text: str, n: int) -> str:
    """The last `n` lines of `text`, each ended by a newline (the text's own final newline is no empty line)."""
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return "".join(line + "\n" for line in lines[-n:])


class KeptJvmFiles:
    """The kept JVMs whose files lie in `directory`, a JVM told from another process by `pattern` (a regex) in its
    command line: a pid file outlives its process, and the pid comes back as someone else's."""

    def __init__(self, files: Files, runner: tool_process.Runner, env: Mapping[str, str], log: Callable[[str], None],
                 directory: str, pattern: str) -> None:
        self.files, self.runner, self.env, self.log, self.dir, self.pattern = files, runner, env, log, directory, pattern

    def path(self, key: str, suffix: str) -> str:
        return os.path.join(self.dir, key + suffix)

    def is_kept(self, pid: str) -> bool:
        if pid_number(pid) is None:
            return False
        done = self.runner.capture(tool_process.Command(["ps", "-o", "args=", "-p", pid], self.env))
        return bool(re.search(self.pattern, done.stdout))

    def stop(self, pid: str) -> bool:
        """The kept JVM <pid> stopped (TERM) -- only while it still is one."""
        if not self.is_kept(pid):
            return False
        try:
            os.kill(int(pid), signal.SIGTERM)
        except OSError:
            return False
        return True

    def stop_all(self, forget: Sequence[str] = (".sock", ".tree")) -> None:
        """--stop-served: every kept JVM stopped, its pid file and its `forget` files removed."""
        for pidf in self.files.matching(self.dir, "*.pid"):
            if not self.files.is_file(pidf):
                continue
            if self.stop(read(self.files, pidf)):
                self.log(f"stopped the kept JVM {read(self.files, pidf)}")
            stem = pidf[:-len(".pid")]
            remove(self.files, pidf, *(stem + suffix for suffix in forget))

    def start(self, shell: Callable[[str, Sequence[str]], object], label: str, tree: str, key: str, keeper: str,
              java: Sequence[str]) -> str:
        """A kept JVM of <tree> started under <key> (scripts/identity-tools's identity_kept_jvm_start, its JVM slot handed
        to `<keeper> --keep-served <pid>`), its tree noted beside it: the JVM's pid."""
        shell("identity_kept_jvm_start", [label, tree, self.path(key, ".log"), self.path(key, ".pid"),
                                          self.path(key, ".keeper.log"), keeper, *java])
        self.files.write_text(self.path(key, ".tree"), tree + "\n")
        return read(self.files, self.path(key, ".pid"))

    def drop_older(self, key: str, tree: str, said: str = "") -> None:
        """An older code of this tree (an edit of this checkout) keeps no JVM of its own; each one stopped is `said`."""
        for treef in self.files.matching(self.dir, "*.tree"):
            stem = treef[:-len(".tree")]
            if self.files.is_file(treef) and os.path.basename(stem) != key and read(self.files, treef) == tree:
                if self.stop(read(self.files, stem + ".pid")) and said:
                    self.log(said)
                remove(self.files, treef, stem + ".pid", stem + ".sock")
