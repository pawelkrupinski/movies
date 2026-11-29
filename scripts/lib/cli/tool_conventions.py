"""WHAT EVERY BASH TOOL SHARED, THE DECISIONS (scripts/lib; scripts/tool-conventions is the command that runs them, the
retired sourced tool-conventions.sh their old shape): the usage text read from a tool's header comment, the local
Mongo's port and URI, and a failure's lines. Pure: the file, the environment and the exit are the command's.

  usage_from_header(text)       the header comment of a tool: from line 2 to the first `set ` line, the `# ` stripped,
                                a leading blank line dropped
  local_mongo_port(env)         $LOCAL_MIRROR_PORT, default 28017
  local_mongo_uri(env, database) the local, password-free Mongo the prod mirror, the it/ suites and the identity tools share
  failure(tool, message, usage) the line(s) a failed tool says: `<tool>: <message>`, and for a caller's mistake the pointer to --help"""
from __future__ import annotations

import re
from typing import List, Mapping


def usage_from_header(text: str) -> str:
    lines = text.splitlines()[1:]
    end = next((i for i, line in enumerate(lines) if i >= 1 and line.startswith("set ")), len(lines) - 1)
    body = [re.sub(r"^# ?", "", line) for line in lines[:max(end, 0)]]
    return "".join(f"{line}\n" for line in (body[1:] if body and body[0] == "" else body))


def local_mongo_port(env: Mapping[str, str]) -> str:
    return env.get("LOCAL_MIRROR_PORT") or "28017"


def local_mongo_uri(env: Mapping[str, str], database: str = "") -> str:
    return f"mongodb://127.0.0.1:{local_mongo_port(env)}/{database}?directConnection=true"


def failure(tool: str, message: str, usage: bool = False) -> List[str]:
    return [f"{tool}: {message}", *([f"{tool}: see {tool} --help"] if usage else [])]
