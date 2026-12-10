"""The pure decisions of one country's what-if (identity_what_if_cli_country.py, identity_what_if_cli_verdict.py): which
files make a kept base side, the argument list of the takes diff, what a control that moved something says, and the count
of the takes a diff moved."""
from __future__ import annotations

from typing import Collection, List, Optional, Sequence


def side_is_kept(files: Collection[str], final: bool) -> bool:
    """Whether a base side's directory holds what a run reads back: its transient, or (without --final) its prod takes."""
    return "transient.tsv" in files or (not final and "prod.tsv" in files)


def moved_in(diffs: Sequence[Sequence[str]]) -> int:
    """The listings the diffs' lines hold, their headers aside; a listing in both the model's and the final diff counts
    once, so the count is the takes diff's own rows."""
    keys = {tuple(line.split("\t")[:3]) for lines in diffs for line in lines if not line.startswith("country")}
    return len(keys)


def diff_args(cc: str, base_dir: str, head_dir: str, judgements: str, tsv: str, verify: bool, json: bool) -> List[str]:
    """The arguments of `identity_what_if.py diff` for one country."""
    return ["diff", "--cc", cc, "--base", base_dir, "--head", head_dir, "--judgements", judgements, "--tsv", tsv,
            *(["--verify"] if verify else []), *(["--json"] if json else [])]


def same_code_failure(same_code: bool, moved: int, cc: str, head_label: str, base: str) -> Optional[str]:
    """The harness error of a control (a head of the base's very code) that moved takes; None when it moved none."""
    if not same_code or moved <= 0:
        return None
    return (f"{cc}: the same code moved {moved} take(s) (head {head_label} = base {base[:12]}): the sides read different "
            "inputs -- a mirror changed under a kept base side or its fence, or live answers one side had and the other "
            "did not (answers above); nothing recorded, the base side dropped -- run again")
