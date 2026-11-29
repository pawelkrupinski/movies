"""THE COMMAND LINES OF THE JVM SEQUENCES THE IDENTITY TOOLS RUN (scripts/lib; scripts/identity-tools is the command that
runs them, identity-tools.sh's identity_locked, identity_java_slotted(_to), identity_kept_jvm_start and
identity_kept_jvm_request their old shape): each is scripts/jvm-gate wrapping another command, so the slot, ticket or
lock is held by the wrapper for that command alone and given back the moment it and its children have ended. Pure: they
build the argv; the caller runs it.

  lock(gate, file, name, wait, tool, command)        <command> while no other agent holds <file> (a download, a layout, a compile)
  slotted(gate, label, command)                      <command> under a JVM slot
  requested(gate, label, job, command)               <command> under a cores-only ticket (one call into a kept JVM)
  kept(gate, label, tree, files, keeper, repo, java) a KEPT JVM started in <tree>, its slot handed to <keeper>
  redirected(cli, out, err, tree, command)           <command> run in <tree>, its stdout into <out> and its stderr into <err>
                                                     (`-` this process's own, `&1` the stdout's): the identity-tools command's own `redirect`"""
from __future__ import annotations

import sys
from dataclasses import dataclass
from typing import List, Sequence

from processes import tool_python


@dataclass(frozen=True)
class KeptFiles:
    log: str
    pid: str
    keeper_log: str


def lock(gate: str, file: str, name: str, wait: str, tool: str, command: Sequence[str]) -> List[str]:
    return [gate, "lock", file, "--name", name, "--wait", wait, "--tool", tool, "--", *command]


def slotted(gate: str, label: str, command: Sequence[str]) -> List[str]:
    return [gate, "slot", label, "--", *command]


def requested(gate: str, label: str, job: str, command: Sequence[str]) -> List[str]:
    return [gate, "cpu", label, job, "--", *command]


def kept(gate: str, label: str, tree: str, files: KeptFiles, keeper: str, repo: str, java: Sequence[str]) -> List[str]:
    return [gate, "keep", label, "--tree", tree, "--log", files.log, "--pid-file", files.pid, "--keeper-log", files.keeper_log,
            "--keeper", keeper, "--dir", repo, "--", *java]


def redirected(cli: str, out: str, err: str, tree: str, command: Sequence[str]) -> List[str]:
    return tool_python.isolated(cli, "redirect", "--out", out, "--err", err, "--cd", tree or ".", "--", *command,
                                python=sys.executable)
