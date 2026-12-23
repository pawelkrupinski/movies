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
from enum import Enum
from typing import Callable, List, Mapping, Optional, Sequence

import tool_process
from processes import machine
from seams.tool_files import Files


def read(files: Files, path: str) -> str:
    """`$(cat path 2>/dev/null)`."""
    try:
        return files.read_text(path).rstrip("\n")
    except OSError:
        return ""


def stop_note(stopped: bool, said: str) -> str:
    """What to say of an older JVM: `said` when one was running."""
    return said if stopped else ""


def forgotten(pidf: str, forget: Sequence[str]) -> List[str]:
    """The files that go with a pid file: its stem plus each suffix."""
    return [pidf[:-len(".pid")] + suffix for suffix in forget]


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
        return machine.send(number, 0)
    except OverflowError:  # a number past what a pid can be
        return False


class Listen(Enum):
    """Where a kept JVM's start stands while its caller waits for it to listen."""
    LISTENING = "listening"
    WAITING = "waiting"
    DIED = "died"
    TIMED_OUT = "timed out"


def listen_state(socket_up: bool, jvm_alive: bool, waited: float, limit: float) -> Listen:
    """The socket up is listening; else a JVM gone is DIED (stuck loading is not: it is alive, never listening), else
    one still silent at the deadline TIMED_OUT, else WAITING."""
    if socket_up:
        return Listen.LISTENING
    if not jvm_alive:
        return Listen.DIED
    return Listen.TIMED_OUT if waited >= limit else Listen.WAITING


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
        return machine.send(int(pid), signal.SIGTERM)

    def stop_all(self, forget: Sequence[str] = (".sock", ".tree")) -> None:
        """--stop-served: every kept JVM stopped, its pid file and its `forget` files removed."""
        for pidf in self.files.matching(self.dir, "*.pid"):
            self.stop_served(pidf, forget)

    def stop_served(self, pidf: str, forget: Sequence[str]) -> None:
        """One kept JVM stopped (a pid file that is no file is skipped), its pid file and `forget` files removed."""
        if not self.files.is_file(pidf):
            return
        pid = read(self.files, pidf)
        stopped = self.stop(pid)
        self.say(f"stopped the kept JVM {pid}" if stopped else "")
        remove(self.files, pidf, *forgotten(pidf, forget))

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
            self.drop_if_older(treef, key, tree, said)

    def drop_if_older(self, treef: str, key: str, tree: str, said: str) -> None:
        stem = treef[:-len(".tree")]
        present = self.files.is_file(treef)
        text = read(self.files, treef) if present else ""
        if present and os.path.basename(stem) != key and text == tree:  # an older code of this tree: under another key, naming this tree
            self.drop(stem, treef, said)

    def drop(self, stem: str, treef: str, said: str) -> None:
        """One older JVM stopped (`said` when it was running), its files removed."""
        stopped = self.stop(read(self.files, stem + ".pid"))
        self.say(stop_note(stopped, said))
        remove(self.files, treef, stem + ".pid", stem + ".sock")

    def say(self, text: str) -> None:
        if text:
            self.log(text)
