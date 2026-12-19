"""WHETHER SOMETHING ANSWERS ON A LOCAL PORT, injected (scripts/lib; CLAUDE.md, "Injected effects": the network reaches a
function through its parameters). The prod tunnel's free-port scan, the tunnel's own liveness and the local Mongo's
reuse all ask it; each gets a `PortProbe` from its composition root -- `SocketProbe` on the real loopback (`NcProbe`, the same question put to `nc`), `OpenPorts`
in a unit test, held alike by port_probe_test.py's contract suite.

  probe.answers(port) -> bool      whether `port` (a string, as the tools carry ports) accepts a TCP connection
  free_port() -> str               a loopback port nobody holds at this moment (it may be taken before its user binds)"""
from __future__ import annotations

import socket
import struct
import subprocess
from typing import AbstractSet, Protocol


class PortProbe(Protocol):
    def answers(self, port: str) -> bool: ...


class SocketProbe:
    """The loopback's own answer. A loopback listener answers in milliseconds (its backlog takes the connection whatever
    its process is doing); only macOS lets a connection to a bound, never listening port hang to the timeout instead of
    refusing it, so the bound is short. A port that is no number answers nothing."""

    def __init__(self, host: str = "127.0.0.1", timeout: float = 0.5) -> None:
        self.host = host
        self.timeout = timeout

    def answers(self, port: str) -> bool:
        try:
            with socket.create_connection((self.host, int(port)), timeout=self.timeout):
                return True
        except (OSError, ValueError):
            return False


class MongoWireProbe:
    """Whether a Mongo server ANSWERS: a TCP connect is not enough (`flyctl proxy` binds its local port before it has a
    working upstream), so this sends a legacy OP_QUERY `{isMaster: 1}` against `admin.$cmd`, the smallest handshake every
    mongod answers without authentication. Any reply header proves bytes flow end to end; it is not parsed (an auth error
    or an "unsupported opcode" still proves the tunnel carries traffic)."""

    # BSON for {isMaster: 1}: int32 length, 0x10 = int32 field, name, value, terminator.
    DOCUMENT = b"\x13\x00\x00\x00\x10isMaster\x00\x01\x00\x00\x00\x00"

    def __init__(self, host: str = "127.0.0.1", timeout: float = 5.0) -> None:
        self.host = host
        self.timeout = timeout

    def answers(self, port: str) -> bool:
        # OP_QUERY body: flags, "admin.$cmd", numberToSkip, numberToReturn, query.
        body = struct.pack("<i", 0) + b"admin.$cmd\x00" + struct.pack("<ii", 0, -1) + self.DOCUMENT
        # Standard header: messageLength, requestID, responseTo, opCode (2004 = OP_QUERY).
        message = struct.pack("<iiii", 16 + len(body), 1, 0, 2004) + body
        try:
            with socket.create_connection((self.host, int(port)), timeout=self.timeout) as connection:
                connection.settimeout(self.timeout)
                connection.sendall(message)
                return len(connection.recv(4)) == 4
        except (OSError, ValueError):
            return False


class NcProbe:
    """`nc -z -w2` on the loopback: the probe the shell tunnel used, kept for the tools whose black-box tests fake `nc`
    on PATH (with-prod-mongo.sh, identity-capture, identity-calibrate). A port that is no number answers nothing."""

    def answers(self, port: str) -> bool:
        if not port.isdigit():
            return False
        done = subprocess.run(["nc", "-z", "-w2", "127.0.0.1", port], stdin=subprocess.DEVNULL,
                              stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, check=False)
        return done.returncode == 0


def free_port() -> str:
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return str(probe.getsockname()[1])


class OpenPorts:
    """The ports a unit test says are taken; a port that is no number answers nothing, as on the real loopback."""

    def __init__(self, taken: AbstractSet[str]) -> None:
        self.taken = taken

    def answers(self, port: str) -> bool:
        return port.isdigit() and port in self.taken
