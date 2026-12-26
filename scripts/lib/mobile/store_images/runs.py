"""The store-image picker's RUNS and PICKS (scripts/store_images.py): what a capture run left on disk, read as the
BOARDS the page shows, and what the owner picked, checked and turned into the published files to replace.

A run is `<root>/<YYYY-MM-DD>/<store>/<locale>/<class>/<city slug>/{001.png…,set.json}` (mobile/store_sets.py writes the
sets), with run.json beside the stores once it is finished. A board is one image slot of a listing -- a store, a locale
and a device class -- with the sets shot for it and the images published there now."""
from __future__ import annotations

import json
import os
import re
from dataclasses import dataclass
from typing import Dict, List, Mapping, Optional, Sequence, Tuple, cast

from mobile.store_sets import SET_FILE
from seams.tool_files import Files

RUN_FILE = "run.json"
DAY = 24 * 60 * 60
RUN_NAME = re.compile(r"\d{4}-\d{2}-\d{2}")


@dataclass(frozen=True)
class Shop:
    """One store: its name on the page, its listings in the repository, the driver shooting it, the device classes it
    shows and the most images it takes for one."""
    title: str
    listings: str
    driver: str
    classes: Mapping[str, str]
    most: int


SHOPS = {
    "app-store": Shop("App Store", "ios/store/listings", "ios/scripts/store_screenshots.py",
                      {"phone-screenshots": "iPhone", "tablet-screenshots": "iPad"}, 10),
    "play": Shop("Google Play", "android/app/src/main/play/listings", "android/scripts/store_screenshots.py",
                 {"phone-screenshots": "Phone"}, 8),
}


@dataclass(frozen=True)
class CandidateSet:
    slug: str
    city: str
    films: int
    rank: int
    shots: Tuple[str, ...]


@dataclass(frozen=True)
class Board:
    shop: str
    locale: str
    shot_class: str
    current: Tuple[str, ...]
    sets: Tuple[CandidateSet, ...]

    @property
    def key(self) -> str:
        return f"{self.shop}/{self.locale}/{self.shot_class}"

    @property
    def published(self) -> str:
        """The published directory, in the repository."""
        return os.path.join(SHOPS[self.shop].listings, self.locale, "graphics", self.shot_class)


@dataclass(frozen=True)
class Pick:
    """One board's new images, in the order they were picked: each a set of the board -- any of them, so a listing may
    mix cities -- and one of its shots."""
    board: Board
    shots: Tuple[Tuple[CandidateSet, str], ...]


# ── runs ──────────────────────────────────────────────────────────────────────
def run_names(files: Files, root: str) -> List[str]:
    """The runs under `root`, newest first."""
    names = files.list(root) if files.is_dir(root) else []
    return sorted((name for name in names if RUN_NAME.fullmatch(name)), reverse=True)


def finished_at(files: Files, run: str) -> Optional[float]:
    """When the run was finished, None while it is not."""
    text = files.read_text_or(os.path.join(run, RUN_FILE), "")
    return float(json.loads(text)["finished"]) if text else None


def run_to_shoot(names: Sequence[str], newest_finished: Optional[float], today: str) -> str:
    """The run a capture writes to: the newest one while it is unfinished (its finished sets are kept), else today's."""
    return names[0] if names and newest_finished is None else today


def is_due(names: Sequence[str], newest_finished: Optional[float], now: float, days: int) -> bool:
    """Whether the scheduled capture runs now: nothing shot yet, the newest run unfinished, or `days` old."""
    return not names or newest_finished is None or now - newest_finished >= days * DAY


# ── boards ────────────────────────────────────────────────────────────────────
def pngs(files: Files, directory: str) -> Tuple[str, ...]:
    return tuple(sorted(files.list(directory, ".png"))) if files.is_dir(directory) else ()


def folders(files: Files, directory: str) -> List[str]:
    """The directories inside `directory`; none when it is missing."""
    names = files.list(directory) if files.is_dir(directory) else []
    return sorted(name for name in names if files.is_dir(os.path.join(directory, name)))


def sets_in(files: Files, directory: str) -> Tuple[CandidateSet, ...]:
    """The finished sets below `directory`, best-ranked city first."""
    found: List[CandidateSet] = []
    for slug in folders(files, directory):
        text = files.read_text_or(os.path.join(directory, slug, SET_FILE), "")
        if text:
            about = json.loads(text)
            found.append(CandidateSet(slug, about["city"], about["films"], about["rank"],
                                      pngs(files, os.path.join(directory, slug))))
    return tuple(sorted(found, key=lambda one: one.rank))


def boards(files: Files, run: str, repository: str) -> List[Board]:
    """Every image slot of every listing the repository holds, with this run's sets for it."""
    found: List[Board] = []
    for shop, about in SHOPS.items():
        for locale in folders(files, os.path.join(repository, about.listings)):
            for shot_class in about.classes:
                empty = Board(shop, locale, shot_class, (), ())
                found.append(Board(shop, locale, shot_class, pngs(files, os.path.join(repository, empty.published)),
                                   sets_in(files, os.path.join(run, empty.key))))
    return found


def has_sets(shown: Sequence[Board]) -> bool:
    return any(board.sets for board in shown)


def as_json(shown: Sequence[Board]) -> List[Dict[str, object]]:
    """The boards as the page reads them; an image is `/now/<board>/<file>` or `/sets/<board>/<city>/<file>`."""
    return [{
        "key": board.key, "shop": SHOPS[board.shop].title, "locale": board.locale,
        "device": SHOPS[board.shop].classes[board.shot_class], "most": SHOPS[board.shop].most,
        "current": [f"/now/{board.key}/{shot}" for shot in board.current],
        "sets": [{"slug": one.slug, "city": one.city, "films": one.films,
                  "shots": [{"name": shot, "url": f"/sets/{board.key}/{one.slug}/{shot}"} for shot in one.shots]}
                 for one in board.sets],
    } for board in shown]


def images(shown: Sequence[Board], run: str, repository: str) -> Dict[str, str]:
    """Each image address the page may ask for, and its file: nothing else is served."""
    found: Dict[str, str] = {}
    for board in shown:
        for shot in board.current:
            found[f"/now/{board.key}/{shot}"] = os.path.join(repository, board.published, shot)
        for one in board.sets:
            for shot in one.shots:
                found[f"/sets/{board.key}/{one.slug}/{shot}"] = os.path.join(run, board.key, one.slug, shot)
    return found


# ── picks ─────────────────────────────────────────────────────────────────────
def picks_of(shown: Sequence[Board], request: object) -> List[Pick]:
    """The page's `[{"board", "shots": [{"set", "name"}]}]`, each checked against what was shown; a ValueError says, in
    words for the page, what is wrong with one."""
    if not isinstance(request, list) or not request:
        raise ValueError("nothing was picked")
    by_key = {board.key: board for board in shown}
    return [pick_of(by_key, cast(Mapping[str, object], one)) for one in cast(List[object], request)]


def pick_of(by_key: Mapping[str, Board], one: Mapping[str, object]) -> Pick:
    board = by_key.get(str(one.get("board")))
    if board is None:
        raise ValueError(f"no listing {one.get('board')}")
    asked = cast(List[Mapping[str, object]], one.get("shots") or [])
    shots = tuple(shot_of(board, str(shot.get("set")), str(shot.get("name"))) for shot in asked)
    most = SHOPS[board.shop].most
    if len(set(shots)) != len(shots) or not 1 <= len(shots) <= most:
        raise ValueError(f"{board.key}: pick 1 to {most} different images")
    return Pick(board, shots)


def shot_of(board: Board, slug: str, name: str) -> Tuple[CandidateSet, str]:
    for one in board.sets:
        if one.slug == slug and name in one.shots:
            return one, name
    raise ValueError(f"{board.key}: no image {name} of {slug}")


def publish(files: Files, picks: Sequence[Pick], run: str, repository: str) -> List[str]:
    """Each picked board's published images replaced by its pick, numbered 001…; the directories changed."""
    changed: List[str] = []
    for pick in picks:
        target = os.path.join(repository, pick.board.published)
        files.make_directories(target)
        for old in pngs(files, target):
            files.remove(os.path.join(target, old))
        for number, (chosen, shot) in enumerate(pick.shots, start=1):
            files.copy_file(os.path.join(run, pick.board.key, chosen.slug, shot),
                            os.path.join(target, f"{number:03d}.png"))
        changed.append(pick.board.published)
    return changed


def play_locales(picks: Sequence[Pick]) -> List[str]:
    """The locales whose Play feature graphic shows a phone screenshot that just changed."""
    return sorted({pick.board.locale for pick in picks if pick.board.shop == "play"})


def commit_message(picks: Sequence[Pick]) -> str:
    lines = [f"- {SHOPS[p.board.shop].title} {p.board.locale} {SHOPS[p.board.shop].classes[p.board.shot_class]}: "
             f"{len(p.shots)} images, {', '.join(dict.fromkeys(chosen.city for chosen, _ in p.shots))}" for p in picks]
    return "New store images, picked from the latest capture\n\n" + "\n".join(lines) + "\n"
