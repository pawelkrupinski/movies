"""listing_history's helpers (scripts/listing_history.py: the runner, the mirror and log endpoints, the title folding) under
real annotations, for the flip_timeline modules: listing_history itself carries none."""
from __future__ import annotations

from collections.abc import Callable, Mapping
from typing import Protocol, cast

import listing_history as _history
from listing_history_changes import timestamp_of  # annotated at its source
from processes import machine  # lib is on the path via listing_history

REPO = _history.REPO
LOGS = cast(str, _history.LOGS)
PROMETHEUS = cast(str, _history.PROMETHEUS)
MIRROR = cast(str, _history.MIRROR)
LOG_LIMIT = cast(int, _history.LOG_LIMIT)

class Run(Protocol):
    """A command's (exit status, output); `stdin`, what it reads on its standard input."""
    def __call__(self, argv: list[str], stdin: str | None = None) -> tuple[int, str]: ...


timestamp = timestamp_of
fold = cast(Callable[[str], str], getattr(_history, "fold"))
seconds = cast(Callable[[str], int], getattr(_history, "seconds"))
re2_escape = cast(Callable[[str], str], getattr(_history, "re2_escape"))
remote_curl = cast(Callable[[str, list[tuple[str, object]]], list[str]], getattr(_history, "_remote_curl"))
run_command: Run = cast(Run, getattr(_history, "run_command"))
wall: Callable[[], float] = machine.wall  # the clock flip_timeline's main reads once
local_mongo_port = cast(Callable[[Mapping[str, str]], str], _history.mongo_local.local_mongo_port)
mirror_database = cast(Callable[[str], str], _history.mongo_local.mirror_database)


def mirror_url(cc: str) -> str:
    """The local mirror's connection string for country `cc`."""
    return MIRROR.format(port=local_mongo_port(machine.environment()), db=mirror_database(cc))
