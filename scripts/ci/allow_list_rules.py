#!/usr/bin/env python3
# Purpose: The drift gate's `allowlists` rule: an allow-list row lands only at a check's birth, a baseline only shrinks
"""THE `allowlists` RULE of commit_rules.py (split out of it): a new check lands green and its allow-lists only shrink;
the known-flips baseline only shrinks; the struck flips take rows by the owner's named decision only. The rule's story
is commit_rules.py's header."""

from __future__ import annotations

import gzip
import json
import re
import subprocess
from dataclasses import dataclass
from typing import Any, Optional, Protocol

import ci_machine
import tool_git
from commit_facts import SLICES, Commit, Opts
from ratchets.tool_git import GitRepo  # the library's: trailers' readings take it, the seams' own GitRepo is another type
import trailers
from trailers import text_at

REGISTRY = ".github/allow-lists.txt"
DRIFT_LISTS = ("test/resources/fixtures/identity-flips-allow.tsv", "test/resources/fixtures/identity-drift-allow.tsv")
BACKLOG = "test/resources/fixtures/identity-flip-backlog.tsv"
# the flips the owner struck from the backlog as an input artefact (scripts.IdentityDrift.struck): rows by his decision only
STRUCK = "test/resources/fixtures/identity-flips-struck.tsv"
SEEDS = "test/resources/fixtures/drift-gate-seeds.tsv"
# the old known-flips baseline (merged into the backlog 2026-11-04) stays for `known`'s history reads
BASELINES = ("test/resources/fixtures/identity-flips-baseline.tsv", BACKLOG)
GATE_PATHS = ".github/identity-drift-gate-paths.txt"
WORKFLOW_ROWS = (".github/workflows/country-convergence-leg.yml", ".github/workflows/identity-model-convergence.yml",
                 ".github/workflows/identity-takes.yml")
TEMPORARY = re.compile(r"^TEMPORARY\b.*\bowner:\s*\S+.*\bremove when\b\s*\S+", re.I)


def rows(text: str) -> list[str]:
    """The data rows of an allow-list: no comment, no blank line, no header (the first other line)."""
    body = [line for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]
    return body[1:]


def registered(registry: str) -> list[str]:
    try:
        return registry_paths(ci_machine.read_text(registry))
    except OSError:
        return []


def registry_paths(text: str) -> list[str]:
    """The paths a registry file lists: one a line, no blank line and no comment."""
    return [line.strip() for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]


class Slices(Protocol):
    """The drift slices committed at a revision's parent: `GitSlices` reads git, a unit test hands a table."""

    def paths(self, rev: str) -> list[str]: ...

    def document(self, rev: str, path: str) -> Optional[dict[str, Any]]: ...


@dataclass(frozen=True)
class Evidence:
    """What the rules read of history, handed in: the commit graph and the committed slices."""
    repo: GitRepo
    slices: Slices


class GitSlices:
    """The slices of this checkout's git (the leaf: each method one read, a revision git cannot answer reads as none)."""

    def __init__(self, git: tool_git.Git) -> None:
        self.git = git

    def paths(self, rev: str) -> list[str]:
        try:
            return self.git.text("ls-tree", "-r", "--name-only", f"{rev}^", "--", SLICES).split("\n")
        except subprocess.CalledProcessError:
            return []

    def document(self, rev: str, path: str) -> Optional[dict[str, Any]]:
        shown = self.git.call("show", f"{rev}^:{path}", quiet=True)
        if shown.code != 0:
            return None
        try:
            return json.loads(gzip.decompress(shown.stdout_bytes))
        except (OSError, ValueError):
            return None


def git_evidence() -> Evidence:
    return Evidence(trailers.repository(None), GitSlices(tool_git.Git.here()))


def before(ev: Evidence, rev: str, path: str) -> list[str]:
    """The revisions before `rev` (newest first) that touched `path`; none for a root commit, which has no parent."""
    return ev.repo.commits(f"{rev}^", [path]) if ev.repo.resolve(f"{rev}^") else []


def check_paths(rev: str, ev: Evidence) -> set[str]:
    """What decides what the drift gate finds, at `rev`: the gate's paths (its lists and baseline aside) and the rows."""
    listed = [line.strip() for line in text_at(rev, GATE_PATHS, ev.repo).splitlines() if line.strip() and not line.startswith("#")]
    return {p for p in listed if not p.endswith("-allow.tsv") and p not in BASELINES} | set(WORKFLOW_ROWS)


BACKLOG_KINDS = ("drift", "population", "wrong")


def explorer_filing(c: "Commit", added: list[str]) -> bool:
    """THE EXPLORER'S FILING (.github/workflows/identity-drift-explorer.yml, filed by agentctl): a commit changing nothing
    but the backlog and the gate's seeds, adding only `drift` rows -- a flip main already shows on a seed the gate did not
    replay. The differential drift gate passes a flip its base shows, so the row hides nothing a change adds."""
    return c.changed <= {BACKLOG, SEEDS} and all(r.split("\t")[0].strip() == "drift" for r in added)


def listing(row: str) -> tuple[str, str, str]:
    """A drift or flips row's listing: country, venue, raw title (a baseline row's seed, its second column, aside)."""
    cols = row.split("\t")
    if cols[0].strip() in BACKLOG_KINDS:  # a backlog row: kind, country, seed, slice, venue, rawTitle, ...
        return _first_three([cols[1]] + cols[4:6])
    if len(cols) > 1 and cols[1].strip().isdigit():
        cols = [cols[0]] + cols[2:]
    return _first_three(cols)


def _first_three(cols: list[str]) -> tuple[str, str, str]:
    country, venue, title = (cols + ["", "", ""])[:3]
    return country.strip(), venue.strip(), title.strip()


Listing = tuple[str, str, str]


def listed_rows(rev: str, ev: Evidence) -> set[Listing]:
    """Every row any earlier revision of the drift or flips list or the baseline held, read before `rev`."""
    out: set[Listing] = set()
    for path in DRIFT_LISTS + BASELINES:
        for old in before(ev, rev, path):
            out |= {listing(r) for r in rows(text_at(old, path, ev.repo))}
    return out


def slice_listing(doc: dict[str, Any], seed: str) -> Listing:
    """The listing (country, venue, raw title) one seed of a drift slice's document holds."""
    parts = seed.split("\x00")
    raw = parts[3] if parts[0] == "N" and len(parts) > 3 else (parts[2] if len(parts) > 2 else "")
    return doc.get("country", ""), parts[1] if len(parts) > 1 else "", raw


def slice_listings(rev: str, ev: Evidence) -> set[Listing]:
    """Every listing a drift slice committed at `rev`'s parent holds."""
    out: set[Listing] = set()
    for path in (p for p in ev.slices.paths(rev) if p.endswith("/slice.json.gz")):
        doc = ev.slices.document(rev, path)
        if doc is not None:
            out |= {slice_listing(doc, seed) for seed in doc.get("seeds", [])}
    return out


def known(rev: str, ev: Evidence, slices_too: bool = True) -> set[Listing]:
    """The listings known before `rev`: every row any earlier revision of the drift or flips list or the baseline held,
    and every listing a drift slice committed at `rev`'s parent holds -- `slices_too` False: the lists' and the
    baseline's alone (a tightened check's baseline birth: a slice holds a listing's past flip, and the tightened check
    sees a new one of it, baselined while the slice passes it, IdentityDriftSlicesSpec)."""
    return listed_rows(rev, ev) | slice_listings(rev, ev) if slices_too else listed_rows(rev, ev)


def is_known(row: Listing, before: set[Listing]) -> bool:
    cc, venue, title = row
    return any(k[0] == cc and k[2] == title and (venue == "*" or k[1] == "*" or k[1] == venue) for k in before)


def existed_before(sha: str, path: str, ev: Evidence) -> bool:
    """Whether any ancestor of `sha` held `path`: a baseline is created once, never made again."""
    return bool(before(ev, sha, path))


def refusal(row: str, births: bool, fixes_red: bool, adds_check: bool, drift_list: bool, before: set[Listing]) -> str | None:
    """Why one row added to an allow-list is refused, or None when it may land."""
    if not births:
        return (f"{row!r}: an allow-list only shrinks -- a finding after its check's birth is fixed, never listed "
                "(a check's birth carries `New-Check: <what>`)")
    if fixes_red:
        return (f"{row!r}: never in a commit carrying `Fixes-Red:` -- a red is fixed, not listed; a check's birth is a "
                "commit of its own (the owner, 2026-10-29)")
    if not adds_check:
        return (f"{row!r}: `New-Check:` but the commit adds no check -- a TEMPORARY row is a newborn check's only (a new "
                "gate, row kind or predicate: a change to the drift gate's paths or the convergence rows)")
    if drift_list and is_known(listing(row), before):
        return (f"{row!r}: a known flip or divergence (an earlier revision of the drift or flips list or the baseline "
                "named it, or a committed drift slice holds it) -- a known flip is on the known-flips baseline, to be "
                "fixed, never a newborn check's TEMPORARY row (the owner, 2026-10-29)")
    if not TEMPORARY.search(row.split("\t")[-1].strip()):
        return (f"{row!r}: a row added at a check's birth is TEMPORARY with an owner and when it goes: "
                "`TEMPORARY owner: <who>; remove when <fix>; <why>`")
    return None


def judge(added: list[str], births: bool, fixes_red: bool = False, adds_check: bool = True,
          drift_list: bool = False, before: set[Listing] | None = None) -> list[str]:
    """Why each row added to an allow-list is refused; empty when every one may land."""
    reasons = [refusal(row, births, fixes_red, adds_check, drift_list, before or set()) for row in added]
    return [reason for reason in reasons if reason is not None]


OWNER_APPROVED = re.compile(r"^(\d{4}-\d{2}-\d{2})\s+\S")
ROW_APPROVED = re.compile(r"^OWNER-APPROVED (\d{4}-\d{2}-\d{2}): \S")


def owner_approved(added: list[str], trailers: list[str]) -> list[str]:
    """Why each row an `Owner-Approved:` commit adds to the known-flips baseline is refused; empty when every one may
    land. The owner's named exception (2026-11-02, CinemaxX Dammtor/Raschplatz "Titans": a flip inherent to which
    listings are present, no mechanism to fix, the rule to be designed later): the commit carries
    `Owner-Approved: <YYYY-MM-DD> <the owner's decision and why>`, and every row it adds says so in its note,
    `OWNER-APPROVED <the same date>: <why>` -- so each such row names its decision where the baseline is read."""
    dates = {m.group(1) for t in trailers if (m := OWNER_APPROVED.match(t))}
    if not dates:
        return [f"`Owner-Approved: {t}`: not `<YYYY-MM-DD> <the owner's decision and why>`" for t in trailers]
    why: list[str] = []
    for row in added:
        m = ROW_APPROVED.match(row.split("\t")[-1].strip())
        if not m or m.group(1) not in dates:
            why.append(f"{row!r}: an `Owner-Approved:` baseline row says so in its note, `OWNER-APPROVED <the trailer's "
                       "date>: <why>` (the known-flips baseline only shrinks but by the owner's named decision)")
    return why


def struck_refusals(c: Commit, path: str, added: list[str]) -> list[str]:
    """The struck flips take a row only by the owner's named decision (no birth, no filing)."""
    if not added:
        return []
    if c.has("Owner-Approved"):
        return [f"{path}: {why}" for why in owner_approved(added, c.trailers["owner-approved"])]
    return [f"{path}: {r!r}: a flip is struck only by the owner's named decision -- `Owner-Approved: "
            "<YYYY-MM-DD> <decision and why>`, the row's decision `OWNER-APPROVED <that date>: <why>` "
            "(no override)" for r in added]


def baseline_lands(c: Commit, path: str, added: list[str], held: set[str], ev: Evidence) -> bool:
    """Whether the baseline's change needs no judging: no row added, its creation, or an explorer's filing."""
    born = not held and not text_at(c.parent, path, ev.repo) and not existed_before(c.sha, path, ev)
    return not added or born or (path == BACKLOG and explorer_filing(c, added))


def tightened_birth(c: Commit, ev: Evidence) -> bool:
    """A tightened check's birth: `New-Check:`, a change to what decides the gate, no `Fixes-Red:`."""
    return c.has("New-Check") and bool(c.changed & check_paths(c.sha, ev)) and not c.has("Fixes-Red")


def baseline_refusals(c: Commit, path: str, added: list[str], held: set[str], ev: Evidence) -> list[str]:
    """The known-flips baseline only shrinks: rows land at its creation, by an explorer's filing, by the owner's named
    decision, or at a tightened check's birth (listings no list or earlier baseline named)."""
    if baseline_lands(c, path, added, held, ev):
        return []
    if c.has("Owner-Approved"):
        return [f"{path}: {why}" for why in owner_approved(added, c.trailers["owner-approved"])]
    if not tightened_birth(c, ev):
        return [f"{path}: {r!r}: the known-flips baseline only shrinks -- a new flip is fixed, never baselined; "
                "only a tightened check's birth (`New-Check:`, a change to what decides the gate, no "
                "`Fixes-Red:`) baselines what it finds (no override)" for r in added]
    listed_before = known(c.sha, ev, slices_too=False)
    return [f"{path}: {r!r}: a known flip or divergence (an earlier revision of a list or the baseline named "
            "it) -- fixed, never baselined again" for r in added if is_known(listing(r), listed_before)]


def drift_list_refusals(c: Commit, path: str, added: list[str], ev: Evidence) -> list[str]:
    """The rows added to an allow-list (a drift or flips list known-listing checked): refused unless a check's birth."""
    drift_list = path in DRIFT_LISTS
    before_known: set[Listing] = known(c.sha, ev) if added and drift_list and c.has("New-Check") else set()
    adds_check = bool(c.changed & check_paths(c.sha, ev))
    return [f"{path}: {why}" for why in judge(added, c.has("New-Check"), c.has("Fixes-Red"), adds_check, drift_list,
                                              before_known)]


def list_refusals(c: Commit, path: str, ev: Evidence) -> list[str]:
    """Why the rows `c` adds to the registered allow-list `path` are refused."""
    held = set(rows(text_at(c.parent, path, ev.repo)))
    added = [r for r in rows(text_at(c.sha, path, ev.repo)) if r not in held]
    if path == STRUCK:
        return struck_refusals(c, path, added)
    if path in BASELINES:
        return baseline_refusals(c, path, added, held, ev)
    return drift_list_refusals(c, path, added, ev)


def allow_lists(c: Commit, opts: Opts) -> list[str]:
    """The registered lists' refusals; `opts` carries the registered paths (`lists`) and the history (`evidence`)."""
    return [why for path in opts["lists"] if path in c.changed for why in list_refusals(c, path, opts["evidence"])]
