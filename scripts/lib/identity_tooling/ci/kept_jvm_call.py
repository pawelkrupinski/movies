"""ONE REQUEST TO A KEPT JVM (scripts/lib; scripts/identity-tools's kept_jvm_call): tools.KeptJvm's framing -- the args
NUL-separated behind their length -- on its unix socket, the answer on stdout as it streams.

  python3 -I -B scripts/lib/identity_tooling/ci/kept_jvm_call.py <socket> <args...>
        -> the request's exit code; 111 when nothing listens at <socket>, 112 when the JVM went away mid-request.
        identity-slice's and identity-what-if's kept JVMs."""
from __future__ import annotations

import socket
import struct
import sys
from typing import List, Optional, Tuple

MARKER = b"\0EXIT "
CHUNK = 65536
NOT_LISTENING, WENT_AWAY = 111, 112


def call(path: str, args: List[str]) -> int:
    conn = socket.socket(socket.AF_UNIX)
    try:
        conn.connect(path)
    except OSError:
        return NOT_LISTENING
    payload = "\0".join(args).encode()
    conn.sendall(struct.pack(">i", len(payload)) + payload)
    held, out = b"", sys.stdout.buffer
    while chunk := conn.recv(CHUNK):
        shown, held, status = streamed(held + chunk)
        out.write(shown)
        out.flush()
        if status is not None:
            return status
    out.write(held)
    out.flush()
    return WENT_AWAY


def streamed(held: bytes) -> Tuple[bytes, bytes, Optional[int]]:
    """(what to show now, what to keep for the next chunk, the exit code once the marker came): the marker may straddle
    two chunks, so the last len(MARKER) - 1 bytes are kept back until more arrives."""
    at = held.find(MARKER)
    if at >= 0:
        return held[:at], b"", int(held[at + len(MARKER):].split(b"\n")[0] or b"1")
    keep = len(MARKER) - 1
    return held[:-keep], held[-keep:], None


def main(argv: List[str]) -> int:
    return call(argv[0], argv[1:])


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
