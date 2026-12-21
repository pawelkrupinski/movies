"""THE VALUES of scripts/identity_slice_cli_modes.py: what a trace's summary keeps, the recording an inputs file names and
the commits `git ls-remote` printed. No IO here."""
from __future__ import annotations

from typing import Iterable, List, NamedTuple


NEED = "identity_family_answers,identity_model_families,identity_traces,identity_agreements"


def freshness_arguments(cc: str, max_lag_hours: str, recorded: str) -> List[str]:
    """What `local-mirror/freshness` is asked: the prod views the slice reads, a lag bound and, when the recording's
    moment is known, that the mirror is not older than it."""
    return [cc, "--quiet", "--max-lag-hours", max_lag_hours, "--need", NEED, *(["--not-before", recorded] if recorded else [])]


def mirror_heading(recorded: str) -> str:
    """The line that heads the mirror's freshness: when the recording was made, if known."""
    return f"prod mirror: the local mirror's freshness (recording made {recorded or 'at an unknown time'}):"


def capture_inputs(families: str) -> str:
    """The inputs file beside an unmatched-cluster capture (`<stem>.json.gz`): the recording it was made from."""
    return families.removesuffix(".json.gz") + ".inputs"


def first_ref(refs: List[str]) -> str:
    """The first ref asked for, this checkout (`.`) when none is."""
    return refs[0] if refs else "."


class MirrorNotice(NamedTuple):
    """What the mirror's freshness says to do: a line to log (empty: nothing) and whether to refuse the run."""
    message: str
    refuse: bool


def mirror_notice(status: int) -> MirrorNotice:
    """Freshness exit 3 WARNs (the mirror is not the recording's moment), any other nonzero refuses: no mirror to read."""
    if status == 3:
        return MirrorNotice("WARNING — THE PROD MIRROR IS NOT FRESH (above): prod's state it reads is not the recording's "
                            "moment; read every PROD line with that in mind", False)
    if status != 0:
        return MirrorNotice("no local prod mirror to read (above): scripts/local-mirror/service.sh install — --prod-mirror "
                            "never reads prod itself", True)
    return MirrorNotice("", False)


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
