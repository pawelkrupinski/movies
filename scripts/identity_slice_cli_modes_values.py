"""THE VALUES of scripts/identity_slice_cli_modes.py: what a trace's summary keeps, the recording an inputs file names and
the commits `git ls-remote` printed. No IO here."""
from __future__ import annotations

from typing import Iterable, List


def summary_lines(lines: Iterable[str]) -> List[str]:
    """The cluster headings, agreements and takes of a WHY trace."""
    return [line.rstrip("\n") for line in lines if line.startswith(("== ", "agreement ", "TAKE "))]


def recording_of_inputs(rows: Iterable[str]) -> str:
    """awk -F'\\t' '$1 == "recording" { print $2 }' over the inputs file's rows."""
    return "\n".join(row.rstrip("\n").split("\t")[1] for row in rows
                     if row.split("\t")[0] == "recording" and "\t" in row)


def tag_commits(ls_remote: str) -> str:
    """The commit of each line of `git ls-remote`'s output."""
    return "\n".join(line.split("\t")[0] for line in ls_remote.splitlines())
