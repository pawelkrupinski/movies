"""WHICH CACHED RECORDINGS STAY (scripts/lib; scripts/identity-recordings prune): the shared cache's recordings
(<cache>/recordings/<run>[-fills-<sum>], laid by identity_recordings.py) grew to 163 GB in 32 directories by 2026-12-24,
nothing ever removing one. PURE: what each directory gets, from what was read of it and of the releases.

Kept: a run the convergence legs replay or replayed last (every country's `hermetic-<cc>.txt` pin, and each country's
newest pin move in `pin-moves.tsv`, its new pin and the one it replaced), the freshest complete nightly
(`prod-latest-<cc>.txt`), the newest NEWEST_COMPLETE recordings holding every country's corpus, and anything used
within UNUSED_DAYS. A fills directory (the pair with a leg's fill assets laid over it, rebuilt from the recording and
those assets) goes after FILLS_UNUSED_DAYS unused, or with its recording. A recording the repository cites by its run
id (a doc's or a test's evidence) goes only once the permanent archive release holds each piece it lays out: what the
release lacks is uploaded first, from the tarballs the download kept, and none kept keeps the directory. Never
removed: one some process holds a download lock of, or used within IN_USE_DAYS. Fail closed: no world (a pin, the
prod-latest or the archive's listing unread, or the citations unsearched) removes nothing.

  plan(held, world, now) -> [Step]       every directory's step, recordings before their fills
  world_of(hermetic, moves, prod_latest, archived, cited) -> World | None   None when any input is missing
  tarballs(run, top, scrapes) -> {archive asset name: path under archive/}   what a download kept, as the archive names it
  unverified(expected, listed) -> [name]  the uploads the release does not hold at their size and sha256"""
from __future__ import annotations

import enum
from dataclasses import dataclass, field
from typing import Dict, FrozenSet, List, Mapping, Optional, Sequence, Tuple

COUNTRIES = ("pl", "de", "uk", "us", "es")
DAY = 86400.0
IN_USE_DAYS = 1
FILLS_UNUSED_DAYS = 7
UNUSED_DAYS = 14
NEWEST_COMPLETE = 3
FILLS = "-fills-"


class Action(enum.Enum):
    KEEP = "keep"
    SKIP = "skip"          # in use: looked at again on the next pass
    REMOVE = "remove"
    ARCHIVE = "archive"    # the uploads first, verified, then removed


@dataclass(frozen=True)
class Held:
    """One cache directory as read: the countries whose tree and corpus it lays out, the tarballs its download kept
    (the archive asset name each would be uploaded as -> its path), when it was last used, whether a download holds it."""
    key: str
    trees: FrozenSet[str]
    corpora: FrozenSet[str]
    last_used: float
    busy: bool = False
    tarballs: Mapping[str, str] = field(default_factory=lambda: {})

    @property
    def run(self) -> str:
        return self.key.split(FILLS, 1)[0]

    @property
    def fills(self) -> bool:
        return FILLS in self.key


@dataclass(frozen=True)
class World:
    """What the releases and the repository say: the runs kept by name, the archive release's asset names, the run ids
    cited."""
    pinned: FrozenSet[str]
    prod_latest: FrozenSet[str]
    archived: FrozenSet[str]
    cited: FrozenSet[str]


@dataclass(frozen=True)
class Step:
    key: str
    action: Action
    why: str
    uploads: Tuple[Tuple[str, str], ...] = ()   # (asset name, local path), for ARCHIVE

    @property
    def removes(self) -> bool:
        return self.action in (Action.REMOVE, Action.ARCHIVE)


def tarballs(run: str, top: Sequence[str], scrapes: Mapping[str, Sequence[str]]) -> Dict[str, str]:
    """The archive asset names of the tarballs a download kept in archive/ (`top`): a tree as it is named
    (enrichment-<cc>-<run>.tar.*), a corpus from the archive as it is (scrapes-<cc>-<run>.tar.*) or from the run's
    artifact (scrape-<cc>/scrapes-<cc>.tar.*, `scrapes` by country) renamed for its run."""
    out = {name: name for name in top if name.startswith(("enrichment-", "scrapes-")) and f"-{run}.tar." in name}
    for cc, names in sorted(scrapes.items()):
        for name in names:
            if name.startswith(f"scrapes-{cc}.tar."):
                out.setdefault(f"scrapes-{cc}-{run}.tar.{name.split('.tar.', 1)[1]}", f"scrape-{cc}/{name}")
    return out


def unverified(expected: Sequence[Tuple[str, int, str]], listed: Sequence[Tuple[str, int, str]]) -> List[str]:
    """The (name, size, sha256 hex) uploads `listed` (name, size, digest) holds at another size or digest, or not at all."""
    held = {name: (size, digest) for name, size, digest in listed}
    return [name for name, size, sha in expected if held.get(name) != (size, f"sha256:{sha}")]


def cited_of(runs: Sequence[str], code: int, stdout: str) -> Optional[FrozenSet[str]]:
    """The runs among git grep's matched words; None when it failed (1 is no match, as no runs asked)."""
    return frozenset(stdout.split()) & frozenset(runs) if code in (0, 1) else None


def removing(steps: Sequence[Step]) -> List[Step]:
    return [s for s in steps if s.removes]


def freed(sizes: Mapping[str, int], failed: Sequence[str]) -> Dict[str, int]:
    """The sizes of the directories that went."""
    return {key: size for key, size in sizes.items() if key not in failed}


def exit_status(world: Optional[World], failed: Sequence[str]) -> int:
    """1 when the inputs were unread (nothing removed) or a step failed, else 0."""
    return 1 if world is None or failed else 0


def first_word(text: str) -> str:
    words = text.split()
    return words[0] if words else ""


def moved_pins(moves: str) -> FrozenSet[str]:
    """Each country's newest pin move (`<at>\\t<cc>\\t<old>\\t<new>`, oldest first): its new pin and the one it replaced."""
    newest: Dict[str, Tuple[str, str]] = {}
    for line in moves.splitlines():
        cells = line.split("\t")
        if len(cells) >= 4 and cells[1] in COUNTRIES:
            newest[cells[1]] = (cells[2], cells[3])
    return frozenset(run for pair in newest.values() for run in pair if run)


def world_of(hermetic: Mapping[str, str], moves: Optional[str], prod_latest: Mapping[str, str],
             archived: Optional[Sequence[str]], cited: Optional[FrozenSet[str]]) -> Optional[World]:
    """The world, or None when anything was not read: a country's pin or prod-latest, the moves, the archive, the
    citations."""
    pins = [first_word(hermetic.get(cc, "")) for cc in COUNTRIES]
    latest = [first_word(prod_latest.get(cc, "")) for cc in COUNTRIES]
    if moves is None or archived is None or cited is None or not all(pins) or not all(latest):
        return None
    return World(frozenset(pins) | moved_pins(moves), frozenset(latest), frozenset(archived), cited)


def unread(held: Sequence[Held]) -> List[Step]:
    return [Step(h.key, Action.KEEP, "inputs unread: nothing removed") for h in held]


def complete(held: Sequence[Held]) -> FrozenSet[str]:
    """The newest NEWEST_COMPLETE recordings holding every country's corpus."""
    whole = sorted((h for h in held if not h.fills and h.corpora >= frozenset(COUNTRIES)),
                   key=lambda h: int(h.run) if h.run.isdigit() else 0, reverse=True)
    return frozenset(h.key for h in whole[:NEWEST_COMPLETE])


def days_unused(h: Held, now: float) -> float:
    return (now - h.last_used) / DAY


def wanted(h: Held) -> List[str]:
    """The archive asset prefixes of every piece the directory lays out."""
    return sorted([f"enrichment-{cc}-{h.run}.tar." for cc in h.trees] + [f"scrapes-{cc}-{h.run}.tar." for cc in h.corpora])


def lacking(h: Held, archived: FrozenSet[str]) -> List[str]:
    """The asset prefixes of the pieces the archive does not hold."""
    return [prefix for prefix in wanted(h) if not any(name.startswith(prefix) for name in archived)]


def kept_tarballs(h: Held, prefixes: Sequence[str]) -> List[Tuple[str, str]]:
    """(asset name, path) of each tarball the download kept of those pieces."""
    return [(name, path) for prefix in prefixes for name, path in sorted(h.tarballs.items()) if name.startswith(prefix)]


def archive_step(h: Held, archived: FrozenSet[str]) -> Step:
    """A cited recording: removed when the archive holds every piece, archived first when the download kept a tarball
    of each it lacks, else kept."""
    missing = lacking(h, archived)
    uploads = kept_tarballs(h, missing)
    unpacked = [prefix for prefix in missing if not any(name.startswith(prefix) for name, _ in uploads)]
    if unpacked:
        return Step(h.key, Action.KEEP, f"cited, not archived, no tarball kept of {' '.join(unpacked)}")
    if uploads:
        return Step(h.key, Action.ARCHIVE, "cited, archived first", tuple(uploads))
    return Step(h.key, Action.REMOVE, "cited, archived")


def recording_step(h: Held, world: World, newest: FrozenSet[str], now: float) -> Step:
    if h.run in world.pinned:
        return Step(h.key, Action.KEEP, "a convergence pin")
    if h.run in world.prod_latest:
        return Step(h.key, Action.KEEP, "prod-latest")
    if h.key in newest:
        return Step(h.key, Action.KEEP, f"one of the newest {NEWEST_COMPLETE} complete")
    if days_unused(h, now) < UNUSED_DAYS:
        return Step(h.key, Action.KEEP, f"used {days_unused(h, now):.0f} d ago")
    if h.run in world.cited:
        return archive_step(h, world.archived)
    return Step(h.key, Action.REMOVE, f"unused {days_unused(h, now):.0f} d, uncited")


def fills_step(h: Held, recording: Optional[Step], now: float) -> Step:
    if recording is None or recording.removes:
        return Step(h.key, Action.REMOVE, "its recording goes")
    if days_unused(h, now) >= FILLS_UNUSED_DAYS:
        return Step(h.key, Action.REMOVE, f"fills unused {days_unused(h, now):.0f} d")
    return Step(h.key, Action.KEEP, f"fills used {days_unused(h, now):.0f} d ago")


def in_use(h: Held, now: float) -> bool:
    return h.busy or days_unused(h, now) < IN_USE_DAYS


def plan(held: Sequence[Held], world: Optional[World], now: float) -> List[Step]:
    if world is None:
        return unread(held)
    newest = complete(held)
    steps = {h.key: Step(h.key, Action.SKIP, "in use") if in_use(h, now) else recording_step(h, world, newest, now)
             for h in held if not h.fills}
    for h in held:
        if h.fills:
            steps[h.key] = Step(h.key, Action.SKIP, "in use") if in_use(h, now) else fills_step(h, steps.get(h.run), now)
    return [steps[h.key] for h in held]
