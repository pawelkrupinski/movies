#!/usr/bin/env python3
# Purpose: choose where run-script-tests --linux keeps its tree slots and remove the idle ones; prints the base
"""Print the base directory of the --linux tree slots and remove the slot trees idle for two days.

    python3 scripts/linux-tree-slots.py <home> <slots>

The base is tree_slots.chosen_base (the cache volume when mounted, else <home>/.cache/movies-linux-tree). Each idle
slot -- of the base and of the retired home base -- is removed under its own flock, so a run holding it is never hit
(the lock file's mtime is its last use, touched by script_tests_linux.Slot). This is the tool's one edge: the clock,
the mount table, the files; the decisions are tree_slots'."""
import fcntl
import os
import shutil
import sys
import time
from typing import Dict, List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from script_tests import tree_slots  # noqa: E402


def used_slots(bases: Sequence[str], slots: int) -> Dict[str, float]:
    """{slot tree: its lock file's mtime} for every slot tree there is."""
    found: Dict[str, float] = {}
    for base in bases:
        for n in range(slots):
            tree = os.path.join(base, f"slot-{n}")
            if os.path.isdir(tree) and os.path.exists(tree + ".lock"):
                found[tree] = os.stat(tree + ".lock").st_mtime
    return found


def remove_unless_held(tree: str) -> None:
    with open(tree + ".lock", "a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            return
        shutil.rmtree(tree, ignore_errors=True)
        print(f"run-script-tests: removed the idle Linux tree {tree}", file=sys.stderr)


def main(argv: List[str]) -> None:
    home, slots = argv[1], int(argv[2])
    env = os.environ
    volume = env.get("RUN_SCRIPT_TESTS_LINUX_VOLUME") or tree_slots.CACHE_VOLUME
    base = tree_slots.chosen_base(env, home, os.path.ismount(volume))
    for tree in tree_slots.idle_slots(used_slots([base, *tree_slots.retired_bases(base, home)], slots), time.time()):
        remove_unless_held(tree)
    print(base)


if __name__ == "__main__":
    main(sys.argv)
