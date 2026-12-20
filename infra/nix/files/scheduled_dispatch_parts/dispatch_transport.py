"""The transport: the one place the dispatcher runs a process or reaches the network (openssl, GitHub's HTTP API).

A part of nix/files/scheduled_dispatch.py, which carries the argument for all of it (the header there).
"""
from __future__ import annotations
import json
import subprocess
import urllib.request
from typing import Any, Dict, Optional, Tuple


def sign(key_file: str, data: bytes) -> Tuple[int, bytes, bytes]:
    """`(exit status, stdout, stderr)` of `openssl dgst -sha256 -sign <key_file>` over `data`."""
    done = subprocess.run(["openssl", "dgst", "-sha256", "-sign", key_file], input=data,
                          capture_output=True, timeout=30)
    return done.returncode, done.stdout, done.stderr


def call(url: str, method: str, bearer: str, body: Optional[Dict[str, Any]]) -> bytes:
    """The body GitHub answered `method url` with (`null` when it is empty); urllib's own errors when it refused."""
    request = urllib.request.Request(
        url, method=method, data=json.dumps(body).encode() if body is not None else None,
        headers={"Authorization": f"Bearer {bearer}", "Accept": "application/vnd.github+json",
                 "X-GitHub-Api-Version": "2022-11-28", "User-Agent": "kinowo-scheduled-dispatch",
                 "Content-Type": "application/json"})
    with urllib.request.urlopen(request, timeout=30) as response:
        return response.read() or b"null"
