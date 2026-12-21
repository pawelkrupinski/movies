"""GH, BOUNDED, for the CI tools a sparse checkout runs (scripts/ci, stdlib only: those jobs check out no scripts/lib,
where tool_github is): `$KINOWO_GH` (default `gh`) with its arguments, its stdout -- a gh that fails, or that is still
running after `timeout` seconds, raises CalledProcessError (124 for the time limit, its stderr saying so), so a hung API
call or artifact download is a failure the caller already handles, never a job that sits until its own limit.

  gh(["api", "repos/{owner}/{repo}/..."], input=None, cwd=None, timeout=None) -> stdout (None: LIMIT)
  gh([...], capture=False)  -> "" (its output goes to this process's: a download's progress stays visible)"""
from __future__ import annotations

import subprocess
from typing import List, Mapping, Optional
import ci_machine  # noqa: E402

LIMIT = 300.0  # seconds: a paginated listing or an artifact download, past which gh is hung, not slow
TIMED_OUT = 124  # `timeout`'s and tool_process's code for a command the bound ended


def gh_binary(env: Mapping[str, str]) -> str:
    """`$KINOWO_GH`, else `gh`."""
    return env.get("KINOWO_GH") or "gh"


def bound_of(timeout: Optional[float]) -> float:
    """The seconds gh may run: the one given, else LIMIT."""
    return LIMIT if timeout is None else timeout


def stdout_of(done: "subprocess.CompletedProcess[str]", argv: List[str]) -> str:
    """What a finished gh printed; CalledProcessError when it failed."""
    if done.returncode != 0:
        raise subprocess.CalledProcessError(done.returncode, argv, done.stdout, done.stderr)
    return done.stdout or ""


def gh(args: List[str], input: Optional[str] = None, cwd: Optional[str] = None, timeout: Optional[float] = None,
       capture: bool = True) -> str:
    argv = [gh_binary(ci_machine.environment()), *args]
    bound = bound_of(timeout)
    try:
        done = ci_machine.run(argv, capture_output=capture, input_text=input, cwd=cwd, timeout=bound)
    except subprocess.TimeoutExpired as e:
        raise subprocess.CalledProcessError(TIMED_OUT, argv, "", f"gh timed out after {bound:g}s") from e
    return stdout_of(done, argv)
