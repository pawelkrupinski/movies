"""Orphaned watchers for scripts/agent-procs: poll loops and waiting tools whose agent session has ended, found from
the process table and the CLAUDE_PID / CLAUDE_CODE_SESSION_ID in each one's environment. Stdlib only."""
from __future__ import annotations

import os
import re
from typing import Dict, List, Mapping, Optional, Set, Tuple

from agent_procs_core import Commands, Process, table_command
from seams.tool_files import Files

# A poll loop or a waiting tool, in a command line or a scratchpad script's text.
WATCHING = re.compile(r"\b(until|while)\b[\s\S]*\bsleep\b|\btail\s+(\S+\s+)*(-[a-zA-Z0-9]*[fF]|--follow)"
                      r"|(^|[\s/])(wait-for|ci-wait)(\s|$)|\bagentctl\s+(inbox\s+)?wait\b")
SCRATCH = re.compile(r"^(/private)?/tmp/|^(/private)?/var/folders/|/scratchpad/")
SESSION_KEYS = ("CLAUDE_PID", "CLAUDE_CODE_SESSION_ID")


def environment_line(files: Files, commands: Commands, pid: int) -> str:
    try:
        return f"{pid} " + files.read_bytes(f"/proc/{pid}/environ").decode(errors="replace").replace("\0", " ")
    except OSError:
        return f"{pid} " + commands.capture(["ps", "eww", "-o", "command=", "-p", str(pid)]).stdout


def environment_lines(files: Files, commands: Commands, environment: Mapping[str, str], pids: Set[int]) -> List[str]:
    if environment.get("AGENT_PROCS_ENV_COMMAND"):
        return commands.capture(table_command(environment, "AGENT_PROCS_ENV_COMMAND", [])).stdout.splitlines()
    return [environment_line(files, commands, pid) for pid in pids]


def session_values(rest: str) -> Dict[str, str]:
    values: Dict[str, str] = {}
    for key in SESSION_KEYS:
        match = re.search(rf"(?:^|\s){key}=(\S+)", rest)
        if match:
            values[key] = match.group(1)
    return values


def session_environments(files: Files, commands: Commands, environment: Mapping[str, str],
                         pids: Set[int]) -> Dict[int, Dict[str, str]]:
    """{pid: {CLAUDE_PID, CLAUDE_CODE_SESSION_ID}} for those of `pids` started by an agent session."""
    return environments_in(environment_lines(files, commands, environment, pids), pids)


def environments_in(lines: List[str], pids: Set[int]) -> Dict[int, Dict[str, str]]:
    """The `<pid> <environment>` lines of the wanted `pids` that name an agent session (a numeric CLAUDE_PID)."""
    out: Dict[int, Dict[str, str]] = {}
    for line in lines:
        head, _, rest = line.partition(" ")
        if not head.isdigit() or int(head) not in pids:
            continue
        values = session_values(rest)
        if values.get("CLAUDE_PID", "").isdigit():
            out[int(head)] = values
    return out


def script_is_watching(files: Files, word: str) -> bool:
    if not (SCRATCH.search(word) and files.is_file(word)):
        return False
    try:
        return bool(WATCHING.search(files.read_text(word, errors="replace")[:256 * 1024]))
    except OSError:
        return False


def watching(files: Files, process: Process, found: Dict[int, Process], depth: int = 0) -> bool:
    """Whether this process is a poll loop / waiting tool, or the `sleep` / `tail` such a loop left behind."""
    if WATCHING.search(process.command):
        return True
    if any(script_is_watching(files, word) for word in process.command.split()[1:3]):
        return True
    if process.first_word in ("sleep", "tail") and depth == 0:
        parent: Optional[Process] = found.get(process.ppid)
        return process.ppid == 1 or (parent is not None and watching(files, parent, found, 1))
    return False


def orphaned_watchers(files: Files, commands: Commands, environment: Mapping[str, str],
                      found: Dict[int, Process]) -> List[Tuple[Process, str]]:
    """[(process, its session id)] for every watcher whose agent session (CLAUDE_PID) has ended."""
    candidates = {p.pid: p for p in found.values() if p.pid != os.getpid() and watching(files, p, found)}
    return orphans_of(candidates, session_environments(files, commands, environment, set(candidates)), found)


def orphans_of(candidates: Dict[int, Process], environments: Dict[int, Dict[str, str]],
               found: Dict[int, Process]) -> List[Tuple[Process, str]]:
    """The candidates whose CLAUDE_PID names no live `claude` process of the table `found`, with their session id."""
    orphans: List[Tuple[Process, str]] = []
    for pid, values in environments.items():
        owner = found.get(int(values["CLAUDE_PID"]))
        if owner is None or owner.first_word != "claude":
            orphans.append((candidates[pid], values.get("CLAUDE_CODE_SESSION_ID", "?")))
    return sorted(orphans, key=lambda pair: pair[0].pid)
