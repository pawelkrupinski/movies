#!/usr/bin/env python3
"""A heap dump (or a live class histogram) of a containerised JVM, asked from the NODE as root
without jcmd or a JDK in the image: HotSpot's attach protocol v1 over the JVM's own socket, reached
through /proc/<host pid>/root. For a worker whose HTTP side (`POST /heapdump`) is wedged or gone.

  sudo python3 dumpheap.py <host pid> <path inside the container>    # dumpheap -live: one full GC, then the dump
  sudo python3 dumpheap.py <host pid> --histo                         # inspectheap -live: jmap -histo:live

The dump lands at the path INSIDE the container — /data/heapdumps/... keeps it on the node's
hostPath (docs/heap-dumps.md). Linux only: it reads /proc/<pid>/status (NSpid) and /proc/<pid>/root."""
import argparse
import os
import signal
import socket
import sys
import time
from typing import List, Optional, Sequence, Tuple


def ns_pid(status_text: str) -> int:
    """The JVM's pid inside its own pid namespace: the last NSpid field (1 for a container's main process)."""
    for line in status_text.splitlines():
        if line.startswith("NSpid:"):
            return int(line.split()[-1])
    return 1


def request(command: str, *args: str) -> bytes:
    """An attach protocol v1 request: version, command, then exactly three arguments, each NUL-terminated."""
    padded = (list(args) + ["", "", ""])[:3]
    return b"".join(part.encode() + b"\0" for part in ["1", command, *padded])


def attach_paths(host_pid: int, pid: int) -> Tuple[str, List[str]]:
    """(the attach listener's socket, the trigger files that start it) of the JVM at `host_pid`, `pid` inside its namespace."""
    root = f"/proc/{host_pid}/root"
    return f"{root}/tmp/.java_pid{pid}", [f"/proc/{host_pid}/cwd/.attach_pid{pid}", f"{root}/tmp/.attach_pid{pid}"]


def attach(node: "Node", host_pid: int, payload: bytes, wait_s: float = 10.0) -> str:
    """Sends `payload` to the JVM's attach listener, starting it (trigger file + SIGQUIT) when absent;
    returns the JVM's whole reply. `node` is the machine's edge (Node)."""
    sock_path, triggers = attach_paths(host_pid, ns_pid(node.status_text(host_pid)))
    try:
        if not node.exists(sock_path):
            node.start_listener(host_pid, triggers)
            deadline = node.deadline(wait_s)
            while not node.arrived(sock_path, deadline):
                node.pause()
        return node.converse(sock_path, payload)
    finally:
        node.remove_all(triggers)


class Node:
    """The node's /proc, files, signals and clock, one effect a call: `attach` decides, this does."""

    def status_text(self, host_pid: int) -> str:
        with open(f"/proc/{host_pid}/status") as f:
            return f.read()

    def exists(self, path: str) -> bool:
        return os.path.exists(path)

    def start_listener(self, host_pid: int, triggers: List[str]) -> None:
        """The trigger files touched, then SIGQUIT: the JVM starts its attach listener."""
        for t in triggers:
            touch_quietly(t)
        os.kill(host_pid, signal.SIGQUIT)

    def deadline(self, wait_s: float) -> float:
        return time.monotonic() + wait_s

    def arrived(self, sock_path: str, deadline: float) -> bool:
        """Whether the listener's socket is there, or the deadline passed."""
        return os.path.exists(sock_path) or time.monotonic() >= deadline

    def pause(self) -> None:
        time.sleep(0.1)

    def remove_all(self, paths: List[str]) -> None:
        for t in paths:
            remove_quietly(t)

    def converse(self, sock_path: str, payload: bytes) -> str:
        return converse(sock_path, payload)


def touch_quietly(path: str) -> None:
    try:
        open(path, "w").close()
    except OSError:
        pass


def remove_quietly(path: str) -> None:
    try:
        os.remove(path)
    except OSError:
        pass


def converse(sock_path: str, payload: bytes) -> str:
    """`payload` sent over the attach listener's socket; its whole reply."""
    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.connect(sock_path)
    s.sendall(payload)
    data = b""
    while chunk := s.recv(65536):
        data += chunk
    s.close()
    return data.decode(errors="replace")


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: Optional[Sequence[str]]) -> None:
    parser = argparse.ArgumentParser(description=DOCSTRING.split("\n\n")[0])
    parser.add_argument("pid", type=int, help="the JVM's pid on the node")
    target = parser.add_mutually_exclusive_group(required=True)
    target.add_argument("path", nargs="?", help="where the dump is written, inside the container")
    target.add_argument("--histo", action="store_true", help="print a live class histogram instead")
    parser.add_argument("--top", type=int, default=30, help="histogram rows shown")
    args = parser.parse_args(argv)
    if args.histo:
        lines = attach(Node(), args.pid, request("inspectheap", "-live")).splitlines()
        print("\n".join(lines[:args.top + 3]))
        print(lines[-1] if lines else "no output")
    else:
        print(attach(Node(), args.pid, request("dumpheap", args.path, "-live")).strip() or "no output")


if __name__ == "__main__":
    main(sys.argv[1:])
