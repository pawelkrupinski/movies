"""listing_history's helpers (scripts/listing_history.py: the runner, the mirror and log endpoints, the title folding) under
real annotations, for the flip_timeline modules: listing_history itself carries none."""
from __future__ import annotations

from collections.abc import Callable, Mapping
from typing import Protocol, cast

import listing_history as _history
import tool_process
from listing_history_changes import timestamp_of  # annotated at its source
from processes import machine  # lib is on the path via listing_history
from seams.tool_files import Files

REPO = _history.REPO
LOGS = cast(str, _history.LOGS)
PROMETHEUS = cast(str, _history.PROMETHEUS)
MIRROR = cast(str, _history.MIRROR)
LOG_LIMIT = cast(int, _history.LOG_LIMIT)

SCRIPT = "{script}"   # a command's argument naming its script's file: `scripted` writes the script there


class Run(Protocol):
    """A command's (exit status, output); `script`, the text an argument `SCRIPT` names the file of."""
    def __call__(self, argv: list[str], script: str = "") -> tuple[int, str]: ...


timestamp = timestamp_of
fold = cast(Callable[[str], str], getattr(_history, "fold"))
seconds = cast(Callable[[str], int], getattr(_history, "seconds"))
re2_escape = cast(Callable[[str], str], getattr(_history, "re2_escape"))
remote_curl = cast(Callable[[str, list[tuple[str, object]]], list[str]], getattr(_history, "_remote_curl"))
process_run = cast(Callable[[tool_process.Runner, Mapping[str, str]], Callable[[list[str]], tuple[int, str]]],
                   getattr(_history, "process_run"))
wall: Callable[[], float] = machine.wall  # the clock flip_timeline's main reads once
local_mongo_port = cast(Callable[[Mapping[str, str]], str], _history.mongo_local.local_mongo_port)
mirror_database = cast(Callable[[str], str], _history.mongo_local.mirror_database)


def mirror_url(cc: str, environment: Mapping[str, str]) -> str:
    """The local mirror's connection string for country `cc`, its port from the environment main handed on."""
    return MIRROR.format(port=local_mongo_port(environment), db=mirror_database(cc))


def scripted(run: Callable[[list[str]], tuple[int, str]], files: Files) -> Run:
    """`run` with a command's script written to a file its `SCRIPT` argument names: a mirror script carries a window's
    member ids and grows to megabytes, past the argument limit as `mongosh --eval` ("[Errno 7] Argument list too long",
    UK --all 2026-12-13: 934 reversals left UNCLASSIFIED), and mongosh reads a pipe on stdin only part way (EAGAIN)."""
    def call(argv: list[str], script: str = "") -> tuple[int, str]:
        with files.scratch("flip-timeline-") as directory:
            path = files.path(directory, "script.js")
            files.write_text(path, script)
            return run([word.replace(SCRIPT, path) for word in argv])
    return call
