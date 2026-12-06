"""Where --linux keeps its tree slots and which of them to drop (pure: values in, values out).

The slots are full copies of the checkout (1.3 GB each, 4 of them); one used once and never again sat on the data volume
for good (5 GB by 2026-12-06). So a slot idle for IDLE_SECONDS is removed by the next run, and the base is the cache
volume when it is mounted: Rancher's VM mounts /Volumes whole, so the path needs no VM edit."""
from __future__ import annotations

import os
from typing import Mapping, Sequence, Tuple

TREE_NAME = "movies-linux-tree"
CACHE_VOLUME = "/Volumes/kinowo-cache"
IDLE_SECONDS = 2 * 24 * 3600


def home_base(home: str) -> str:
    return os.path.join(home, ".cache", TREE_NAME)


def chosen_base(env: Mapping[str, str], home: str, volume_mounted: bool) -> str:
    """$RUN_SCRIPT_TESTS_LINUX_TREE, else the cache volume's when mounted (its path $RUN_SCRIPT_TESTS_LINUX_VOLUME),
    else under the home's .cache."""
    if env.get("RUN_SCRIPT_TESTS_LINUX_TREE"):
        return env["RUN_SCRIPT_TESTS_LINUX_TREE"]
    volume = env.get("RUN_SCRIPT_TESTS_LINUX_VOLUME") or CACHE_VOLUME
    return os.path.join(volume, TREE_NAME) if volume_mounted else home_base(home)


def retired_bases(chosen: str, home: str) -> Sequence[str]:
    """The bases an earlier run may have used and this one does not: their idle slots go too."""
    return [b for b in (home_base(home),) if b != chosen]


def idle_slots(last_used: Mapping[str, float], now: float, idle: float = IDLE_SECONDS) -> Sequence[str]:
    """The slot trees (by path) whose last use is `idle` seconds or more before `now`, oldest first."""
    stale: Sequence[Tuple[float, str]] = sorted((t, p) for p, t in last_used.items() if now - t >= idle)
    return [p for _, p in stale]
