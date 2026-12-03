"""The exemption rows commits added, and the trailer that admits them (AN AGENT'S ROW ADDED): the commit's own
`Coupling: exempt <Class> — <reason>` trailer (the row's date and why are the one exception model's, linted by
scripts/design-rules/coupling_exemptions.py); and the weekly list of the rows added since a day (`new-exemptions`) the
owner strikes from."""
from __future__ import annotations

import re
import subprocess
from typing import Dict, List, Optional, Tuple

import trailers
from coupling_exemption_table import exemption_columns
from coupling_reasons import EXEMPT_TRAILER, REASON_SHAPE, reason_problems
from coupling_rows import EXEMPTIONS_PATH
from trailers import text_at as file_at
import tool_git


def coupling_trailers(sha: str) -> List[str]:
    """The `Coupling:` trailers of `sha` as git reads them (the final trailer block)."""
    out = tool_git.Git.here().text("log", "-1", "--format=%(trailers:key=Coupling,valueonly,unfold,separator=%x1e)", sha)
    return [v.strip() for v in out.split("\x1e") if v.strip()]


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
    out: List[str] = []
    for sha in tool_git.Git.here().text("rev-list", "--reverse", rng, "--", EXEMPTIONS_PATH).split():
        added = rows_added(sha)
        if not added:
            continue
        values = coupling_trailers(sha)
        subject = tool_git.Git.here().text("log", "-1", "--format=%s", sha).strip()
        for cols in added:
            out += row_problems(f"{sha[:9]} {subject}: {cols[0]} {cols[1]}", cols, values)
    return out


def print_added(sha: str, present: Dict[Tuple[str, str], List[str]]) -> int:
    """One commit's added exemption rows, each with its date, reason and trailer; how many there were."""
    values = coupling_trailers(sha)
    day, subject = tool_git.Git.here().text("log", "-1", "--format=%cs%x1f%s", sha).strip().split("\x1f", 1)
    found = 0
    for cols in rows_added(sha):
        found += 1
        kind, pattern, added, why, limit = cols[:5]
        struck = "" if (kind, pattern) in present else " (struck since)"
        print(f"- {added or day} {sha[:9]} `{kind}` **{pattern}**{struck} ({limit}): {why}")
        print(f"  commit: {subject}")
        reason = exempt_trailer(pattern, values)
        print(f"  trailer: Coupling: exempt {pattern.rsplit('.', 1)[-1]} — {reason}" if reason is not None else "  trailer: none")
    return found


def new_exemptions(since: str, rev: str = "") -> int:
    """The exemption rows added since `since` (`7d`, or anything `git log --since` reads) on `rev` (default origin/main,
    else HEAD): each one's date, commit, reason and trailer, and whether it is still in the table -- the weekly list the
    owner strikes from (`scripts/coupling-report --new-exemptions --since 7d`)."""
    if not rev:
        rev = "origin/main" if subprocess.run(["git", "rev-parse", "-q", "--verify", "origin/main"],
                                              capture_output=True).returncode == 0 else "HEAD"
    days = re.fullmatch(r"(\d+)d", since)
    after = f"{days.group(1)} days ago" if days else since
    shas = tool_git.Git.here().text("log", "--reverse", f"--since={after}", "--format=%H", rev, "--", EXEMPTIONS_PATH).split()
    present = exemption_columns(file_at(rev, EXEMPTIONS_PATH))
    print(f"# Coupling exemptions added since {since} (on {rev}, {EXEMPTIONS_PATH})\n")
    found = sum(print_added(sha, present) for sha in shas)
    if not found:
        print("No exemption rows added.")
    print(f"\nTo strike one: drop its row from {EXEMPTIONS_PATH} (no trailer needed) and cut the class below the limit.")
    return 0


def unadmitted_refused(rng: str, exemptions_path: str) -> bool:
    """Whether a commit of `rng` adds an exemption row with no admitting trailer; says each."""
    unadmitted = unadmitted_exemptions(rng)
    if unadmitted:
        print(f"AN EXEMPTION ROW IS NOT ADMITTED in {rng} ({exemptions_path}): a row added carries the commit's own"
              " `Coupling: exempt <Class> — <reason>` trailer, its reason specific:")
        for item in unadmitted:
            print(f"  - {item}")
        print(f"  The reason: {REASON_SHAPE}.")
        trailers.print_misplaced(rng, "Coupling", EXEMPTIONS_PATH)
    return bool(unadmitted)
