"""A SHELL TOOL'S COMMAND, called from a Python tool (scripts/lib): a command of scripts/tool-conventions (the retried gh
download, the local Mongo's URI) run with the arguments given, its status the call's -- and, until identity-tools.sh moves
too, a FUNCTION of a shell library sourced in a bash of its own. Its stdout is the answer; its stderr is passed on.

  tool_command(env, script, command, args, log=PATH)   `<script> <command> <args>` as a Command (scripts/tool-conventions)
  tool_capture(runner, env, script, command, args)     the same, run: its stdout, its stderr passed on

  shell_function(runner, env, "scripts/tool-conventions.sh", "gh_download", [...]) -> Captured
  shell_function(..., then='echo "$MEASURE_PUSH_ERROR"')  a line run after the function, the function's status kept
  shell_function(..., prelude='IDENTITY_TOOL=x')  a line run after sourcing, before the function (a variable, a log)
  shell_command(env, library, function, args, log=PATH)  the same call as a Command, for a runner's `run` (its output
                                                         into a log) or a process started in the background
  download_run(runner, env, timeout, run, pattern, directory) -> whether gh_download laid the run's artifacts
                                                                  matching `pattern` into `directory`"""
from __future__ import annotations

import os
from typing import Mapping, Optional, Sequence

import tool_process

CONVENTIONS = "scripts/tool-conventions"
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))


def tool_command(env: Mapping[str, str], script: str, command: str, args: Sequence[str],
                 log: Optional[str] = None) -> tool_process.Command:
    return tool_process.Command([os.path.join(ROOT, script), command, *args], env, log=log)


def tool_capture(runner: tool_process.Runner, env: Mapping[str, str], script: str, command: str,
                 args: Sequence[str]) -> tool_process.Captured:
    return tool_process.capture_loudly(runner, tool_command(env, script, command, args))


def shell_command(env: Mapping[str, str], library: str, function: str, args: Sequence[str], then: str = "",
                  prelude: str = "", log: Optional[str] = None) -> tool_process.Command:
    script = f'. "$1" || exit 2; shift; {prelude or ":"}; {function} "$@"; rc=$?; {then or ":"}; exit "$rc"'
    return tool_process.Command(["bash", "-c", script, function, os.path.join(ROOT, library), *args], env, log=log)


def shell_function(runner: tool_process.Runner, env: Mapping[str, str], library: str, function: str,
                   args: Sequence[str], then: str = "", prelude: str = "") -> tool_process.Captured:
    return tool_process.capture_loudly(runner, shell_command(env, library, function, args, then, prelude))


def download_run(runner: tool_process.Runner, env: Mapping[str, str], timeout: float, run: str, pattern: str,
                 directory: str) -> bool:
    """`gh run download <run> --pattern <pattern> --dir <directory>` through scripts/tool-conventions's gh-download
    (bounded, a failed read asked again, absent told from failed)."""
    return tool_capture(runner, env, CONVENTIONS, "gh-download", [
        str(int(timeout)), "run", "download", run, "--pattern", pattern, "--dir", directory]).code == 0
