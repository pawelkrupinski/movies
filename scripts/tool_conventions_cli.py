#!/usr/bin/env python3
"""WHAT EVERY BASH TOOL IN THIS REPOSITORY SHARES, AS A COMMAND (scripts/tool-conventions runs this; it replaces the sourced
tool-conventions.sh, whose frozen copy answers when KINOWO_TOOL_CONVENTIONS_LEGACY=1). A tool calls it instead of
sourcing a library: nothing here runs in the caller's shell, so a failing step is the caller's `|| exit`.

  tool-conventions usage-from-header <file>      the header comment of <file> (the caller passes "$0")
  tool-conventions bounded <seconds> <cmd...>    the command, ended once it outlasts <seconds> (exit 124), else its own
                                                 status; a process group of its own, ended whole; 64 when <seconds> is
                                                 no positive whole number. BOUNDED_ON_TIMEOUT=<executable>: run at the
                                                 deadline with the group's id (scripts/stall-report.sh)
  tool-conventions gh-download <seconds> <gh args...>   0 got it, 3 absent, 1 failed: bounded and retried; a public
                                                 release asset from its public URL (scripts/lib/vcs/gh_download.py)
  tool-conventions gh-release-public <seconds> <gh args...>   one asset from its public URL (4: not one it serves)
  tool-conventions gh-rate-limit-wait            the seconds until a spent API rate limit resets
  tool-conventions prod-latest-run <cc>          the freshest complete nightly recording's run id
  tool-conventions local-mongo-port              127.0.0.1:$LOCAL_MIRROR_PORT's port (default 28017)
  tool-conventions local-mongo-uri [database]    the local, password-free Mongo's URI, a direct connection
  tool-conventions die <message...>              `<tool>: <message>` on stderr, exit $DIE_STATUS (default 1)
  tool-conventions usage-error <message...>      the same and a pointer to --help, exit 2
                                                 (the tool's name: $TOOL_NAME, default tool-conventions)

Exit: the command's own; 64 usage."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from cli import tool_conventions  # noqa: E402
from processes import tool_bounded  # noqa: E402
from vcs import gh_download  # noqa: E402

NAME = "tool-conventions"
GH_COMMANDS = {"gh-download": "download", "gh-release-public": "public", "gh-rate-limit-wait": "rate-limit-wait",
               "prod-latest-run": "prod-latest"}


def usage_from_header(args: Sequence[str]) -> int:
    path = args[0] if args else ""
    if not os.path.isfile(path):
        sys.stderr.write(f"{NAME}: usage-from-header <file>: no such file '{path}'\n")
        return 64
    with open(path) as f:
        sys.stdout.write(tool_conventions.usage_from_header(f.read()))
    return 0


def bounded(args: Sequence[str]) -> int:
    seconds = args[0] if args else ""
    if not seconds.isdigit() or int(seconds) == 0:
        sys.stderr.write(f"bounded: <seconds> must be a positive whole number, not '{seconds}'\n")
        return 64
    return tool_bounded.main(list(args))


def failed(env: Mapping[str, str], args: Sequence[str], usage: bool) -> int:
    tool = env.get("TOOL_NAME") or NAME
    for line in tool_conventions.failure(tool, " ".join(args), usage):
        sys.stderr.write(line + "\n")
    return 2 if usage else int(env.get("DIE_STATUS") or 1)


def run(argv: List[str], env: Mapping[str, str]) -> int:
    command, args = (argv[0], argv[1:]) if argv else ("", [])
    if command == "usage-from-header":
        return usage_from_header(args)
    if command == "bounded":
        return bounded(args)
    if command in GH_COMMANDS:
        return gh_download.main([GH_COMMANDS[command], *args])
    if command == "local-mongo-port":
        print(tool_conventions.local_mongo_port(env))
        return 0
    if command == "local-mongo-uri":
        print(tool_conventions.local_mongo_uri(env, args[0] if args else ""))
        return 0
    if command in ("die", "usage-error"):
        return failed(env, args, command == "usage-error")
    sys.stderr.write(f"usage: {NAME} usage-from-header|bounded|gh-download|gh-release-public|gh-rate-limit-wait|"
                     "prod-latest-run|local-mongo-port|local-mongo-uri|die|usage-error ... (see the header)\n")
    return 64


if __name__ == "__main__":
    sys.exit(run(sys.argv[1:], os.environ))
