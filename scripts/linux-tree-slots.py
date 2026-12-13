#!/usr/bin/env python3
# Purpose: choose where run-script-tests --linux keeps its tree slots and remove the idle ones; prints the base
"""Print the base directory of the --linux tree slots and remove the slot trees idle for two days.

    python3 scripts/linux-tree-slots.py <home> <slots>

The base is tree_slots.chosen_base (the cache volume when mounted, else <home>/.cache/movies-linux-tree). Each idle
slot -- of the base and of the retired home base -- is removed under its own flock, so a run holding it is never hit
(the lock file's mtime is its last use, touched by script_tests_linux.Slot). This is the tool's one edge: the clock,
the mount table, the files; the decisions are tree_slots'."""
import os
import sys
from typing import Dict, List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from script_tests import tree_slots  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import held_now  # noqa: E402


def used_slots(files: Files, bases: Sequence[str], slots: int) -> Dict[str, float]:
    """{slot tree: its lock file's mtime} for every slot tree there is."""
    trees = [os.path.join(base, f"slot-{n}") for base in bases for n in range(slots)]
    return {tree: files.mtime(tree + ".lock") for tree in trees if files.is_dir(tree) and files.exists(tree + ".lock")}


def remove_unless_held(files: Files, tree: str) -> None:
    with held_now(tree + ".lock") as held:  # the lock's own descriptor: the flock lives and dies with the block
        if held:
            files.remove_tree(tree)
            print(f"run-script-tests: removed the idle Linux tree {tree}", file=sys.stderr)


def main(argv: List[str]) -> None:
    home, slots = argv[1], int(argv[2])
    env = machine.environment()
    volume = env.get("RUN_SCRIPT_TESTS_LINUX_VOLUME") or tree_slots.CACHE_VOLUME
    base = tree_slots.chosen_base(env, home, os.path.ismount(volume))
    files = Files.here()
    for tree in tree_slots.idle_slots(used_slots(files, [base, *tree_slots.retired_bases(base, home)], slots), machine.wall()):
        remove_unless_held(files, tree)
    print(base)


if __name__ == "__main__":
    main(sys.argv)
