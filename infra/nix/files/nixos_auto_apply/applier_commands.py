"""The commands: the one place the applier starts a process.

A part of nix/files/nixos-auto-apply.py, which carries the argument for all of it (the header there).
"""
from __future__ import annotations
import subprocess


def execute(argv: list[str], cwd: str | None, env: dict[str, str] | None,
            timeout: int) -> subprocess.CompletedProcess[str]:
    """`argv` run to its end with its output captured; FileNotFoundError or TimeoutExpired when it could not."""
    return subprocess.run(argv, cwd=cwd, env=env, capture_output=True, text=True, timeout=timeout)
