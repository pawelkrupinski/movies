"""The pure decisions of identity_slice_cli_drift.py: a replay's verdict line and what its logs mention."""
from __future__ import annotations

from typing import Sequence

VERDICT = "## DRIFT VERDICT: "


def last_verdict(text: str) -> str:
    """The replay's last `## DRIFT VERDICT: ` line's verdict, none when it printed no such line."""
    found = [line[len(VERDICT):] for line in text.splitlines() if line.startswith(VERDICT)]
    return found[-1] if found else ""


def mentioned_in(needle: str, texts: Sequence[str]) -> bool:
    """Whether any of the texts holds the needle."""
    return any(needle in text for text in texts)


EMITTED = "--emit-slice: "


def emitted_slices(text: str) -> list[str]:
    """The directories of the first stage's `--emit-slice: <dir>` lines."""
    return [line[len(EMITTED):] for line in text.split("\n") if line.startswith(EMITTED)]
