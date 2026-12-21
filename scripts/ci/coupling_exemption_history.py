"""The exemption rows commits added, and the trailer that admits them (AN AGENT'S ROW ADDED): the commit's own
`Coupling: exempt <Class> — <reason>` trailer (the row's date and why are the one exception model's, linted by
scripts/design-rules/coupling_exemptions.py). The weekly list of the rows added is scripts/design-rules/weekly_exceptions.py's."""
from __future__ import annotations

from itertools import chain
from typing import List, Optional

import trailers
from coupling_exemption_table import exemption_columns
from ratchets.reasons import EXEMPT_TRAILER, REASON_SHAPE, reason_problems  # the shared library's, on the path since trailers
from coupling_rows import EXEMPTIONS_PATH
import tool_git


def split_trailers(out: str) -> List[str]:
    """The non-blank values of git's `\\x1e`-separated trailer output."""
    return [v.strip() for v in out.split("\x1e") if v.strip()]


def coupling_trailers(sha: str) -> List[str]:
    """The `Coupling:` trailers of `sha` as git reads them (the final trailer block)."""
    out = tool_git.Git.here().text("log", "-1", "--format=%(trailers:key=Coupling,valueonly,unfold,separator=%x1e)", sha)
    return split_trailers(out)


def exempt_trailer(pattern: str, values: List[str]) -> Optional[str]:
    """The reason of `sha`'s `Coupling: exempt <pattern> — <reason>` trailer (its full or simple name), None for none."""
    names = {pattern, pattern.rsplit(".", 1)[-1]}
    found = [m.group(2) for m in (EXEMPT_TRAILER.match(v) for v in values) if m and m.group(1) in names]
    return found[0] if found else None


def rows_added(sha: str) -> List[List[str]]:
    """The fan-out exemption rows commit `sha` adds (a commit creating the table adds none: no step)."""
    before, after = trailers.text_at(f"{sha}^", EXEMPTIONS_PATH), trailers.text_at(sha, EXEMPTIONS_PATH)
    if not before or not after:
        return []
    old = exemption_columns(before)
    return [cols for key, cols in sorted(exemption_columns(after).items()) if key not in old]


def row_problems(where: str, cols: List[str], values: List[str]) -> List[str]:
    """Why one added row of a commit (its columns, the commit's `Coupling:` trailers) has no admitting trailer."""
    pattern = cols[1]
    reason = exempt_trailer(pattern, values)
    if reason is None:
        return [f"{where}: no `Coupling: exempt {pattern.rsplit('.', 1)[-1]} — <reason>` trailer in the commit's final trailer block"]
    return [f"{where}: its trailer's reason ({reason!r}): {p}" for p in reason_problems(pattern, reason)]


def unadmitted_exemptions(rng: str) -> List[str]:
    """Each fan-out or package exemption row a commit of `rng` adds without its own `Coupling: exempt <Class> — <reason>`
    trailer, or with a generic reason in it (AN AGENT'S ROW ADDED)."""
    shas = tool_git.Git.here().text("rev-list", "--reverse", rng, "--", EXEMPTIONS_PATH).split()
    return list(chain.from_iterable(map(commit_problems, shas)))


def commit_problems(sha: str) -> List[str]:
    """What is wrong with the exemption rows `sha` adds (none when it adds none)."""
    added = rows_added(sha)
    return added_problems(sha, added) if added else []


def added_problems(sha: str, added: List[List[str]]) -> List[str]:
    """Each added row's problems against the commit's own `Coupling:` trailers."""
    values = coupling_trailers(sha)
    subject = tool_git.Git.here().text("log", "-1", "--format=%s", sha).strip()
    return list(chain.from_iterable(row_problems(f"{sha[:9]} {subject}: {cols[0]} {cols[1]}", cols, values)
                                    for cols in added))


def refusal_text(rng: str, exemptions_path: str, unadmitted: List[str]) -> str:
    """What the refusal says: the rule, each unadmitted row, the reason's shape."""
    lines = [f"AN EXEMPTION ROW IS NOT ADMITTED in {rng} ({exemptions_path}): a row added carries the commit's own"
             " `Coupling: exempt <Class> — <reason>` trailer, its reason specific:",
             *(f"  - {item}" for item in unadmitted), f"  The reason: {REASON_SHAPE}."]
    return "".join(f"{line}\n" for line in lines)


def unadmitted_refused(rng: str, exemptions_path: str) -> bool:
    """Whether a commit of `rng` adds an exemption row with no admitting trailer; says each."""
    unadmitted = unadmitted_exemptions(rng)
    if unadmitted:
        print(refusal_text(rng, exemptions_path, unadmitted), end="")
        trailers.print_misplaced(rng, "Coupling", EXEMPTIONS_PATH)
    return bool(unadmitted)
