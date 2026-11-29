"""THE SHELL TOOLS' COMMANDS, called from a Python tool (scripts/lib): a command of scripts/tool-conventions (the retried gh
download, the local Mongo's URI) or of scripts/identity-tools (the recording cache, a ref's tree, the JVM sequences) run
with the arguments given, its status the call's. Its stdout is the answer; its stderr is passed on.

  tool_command(env, script, command, args, log=PATH)   `<script> <command> <args>` as a Command
  tool_capture(runner, env, script, command, args)     the same, run: its stdout, its stderr passed on
  identity_command(env, tool, command, args, log=PATH) a command of scripts/identity-tools, IDENTITY_TOOL=<tool>
  identity_capture(runner, env, tool, command, args)   the same, run

  download_run(runner, env, timeout, run, pattern, directory) -> whether gh_download laid the run's artifacts
                                                                  matching `pattern` into `directory`"""
from __future__ import annotations

import os
from typing import Mapping, Optional, Sequence

import tool_process

CONVENTIONS = "scripts/tool-conventions"
IDENTITY_TOOLS = "scripts/identity-tools"
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))


def tool_command(env: Mapping[str, str], script: str, command: str, args: Sequence[str],
                 log: Optional[str] = None) -> tool_process.Command:
    return tool_process.Command([os.path.join(ROOT, script), command, *args], env, log=log)


def tool_capture(runner: tool_process.Runner, env: Mapping[str, str], script: str, command: str,
                 args: Sequence[str]) -> tool_process.Captured:
    return tool_process.capture_loudly(runner, tool_command(env, script, command, args))


def identity_command(env: Mapping[str, str], tool: str, command: str, args: Sequence[str],
                     log: Optional[str] = None) -> tool_process.Command:
    """A command of scripts/identity-tools, run as `tool` (its log lines say so)."""
    return tool_command({**env, "IDENTITY_TOOL": tool}, IDENTITY_TOOLS, command, args, log)


def identity_capture(runner: tool_process.Runner, env: Mapping[str, str], tool: str, command: str,
                     args: Sequence[str]) -> tool_process.Captured:
    return tool_process.capture_loudly(runner, identity_command(env, tool, command, args))


def download_run(runner: tool_process.Runner, env: Mapping[str, str], timeout: float, run: str, pattern: str,
                 directory: str) -> bool:
    """`gh run download <run> --pattern <pattern> --dir <directory>` through scripts/tool-conventions's gh-download
    (bounded, a failed read asked again, absent told from failed)."""
    return tool_capture(runner, env, CONVENTIONS, "gh-download", [
        str(int(timeout)), "run", "download", run, "--pattern", pattern, "--dir", directory]).code == 0
