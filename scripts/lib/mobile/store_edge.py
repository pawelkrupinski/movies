"""The store-screenshot drivers' EDGE (scripts/lib/mobile/store_screenshots_common.py takes it injected): the disk, the
network, the clock and macOS's `open` the shared engine touches, one effect a call. The engine decides over what these
hand back; a test hands it a fake Edge."""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import time
import urllib.request
from typing import Iterable, List, Mapping, Sequence


# The site's edge refuses urllib's own name (403), so a request says what it is
USER_AGENT = "kinowo-store-screenshots/1.0"


def request_for(url: str) -> urllib.request.Request:
    return urllib.request.Request(url, headers={"User-Agent": USER_AGENT})


def fetch_json(url: str, timeout: float) -> object:
    with urllib.request.urlopen(request_for(url), timeout=timeout) as response:
        return json.loads(response.read())


def make_directory(path: str) -> str:
    os.makedirs(path, exist_ok=True)
    return path


def naps(env: Mapping[str, str], seconds: float) -> None:
    if env.get("STORE_NAPS", "1") != "0":
        time.sleep(seconds)


def next_shot_number(directory: str) -> int:
    """One past the highest N.png in `directory` (numerically: 10 after 9, 008 as eight), or 1: runs APPEND."""
    try:
        names = os.listdir(directory)
    except OSError:
        return 1
    return after_highest(names)


def after_highest(names: Sequence[str]) -> int:
    """One past the highest N.png among `names`, or 1."""
    numbers = [int(n[:-4]) for n in names if n.endswith(".png") and re.fullmatch(r"[0-9]+", n[:-4])]
    return max(numbers, default=0) + 1


def existing(paths: Iterable[str]) -> List[str]:
    return list(filter(os.path.isfile, paths))


class Edge:
    """The engine's machine, one effect a call (every function of store_screenshots_common takes the Edge)."""

    def __init__(self, env: Mapping[str, str]) -> None:
        self.env = env

    def fetch_json(self, url: str, timeout: float) -> object:
        return fetch_json(url, timeout)

    def nap(self, seconds: float) -> None:
        naps(self.env, seconds)

    def make_directory(self, path: str) -> str:
        return make_directory(path)

    def next_shot_number(self, directory: str) -> int:
        return next_shot_number(directory)

    def existing(self, paths: Iterable[str]) -> List[str]:
        return existing(paths)

    def write_json(self, path: str, value: object) -> None:
        with open(path, "w") as out:
            json.dump(value, out)

    def has_opener(self) -> bool:
        return shutil.which("open", path=self.env.get("PATH")) is not None

    def run_opener(self, noise: str, shots: Sequence[str]) -> None:
        with open(noise, "ab") as out:
            subprocess.call(["open", "-a", "Preview", *shots], stdout=out, stderr=out, stdin=subprocess.DEVNULL,
                            env=dict(self.env))
