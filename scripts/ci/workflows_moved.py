#!/usr/bin/env python3
# Purpose: Did main's .github/workflows change since this job's checkout? Exit 0 when it did (a bot's stale-base push was refused for it), 1 when not
"""DID MAIN'S WORKFLOWS MOVE UNDER A BOT'S RUN? (.github/workflows/scala-steward.yml, after a failed sweep.) GitHub refuses a branch
pushed by an App without the `workflows` permission when its .github/workflows differs from main's, though the bot changed none of it:
a sweep that cloned main, then pushed after main gained a workflow change, fails for its stale base (Scala Steward #250: cloned 06:15:57,
library-parity.yml landed 06:17:36, push refused 06:19:03). The remedy is a fresh clone, and only for that cause: main's tip is fetched
and compared with this checkout, so a sweep that failed while no workflow moved stays red.

  workflows_moved.py        in the job's checkout of main; exit 0 moved (each file named), 1 not moved, else git's failure"""
from __future__ import annotations

import os
import sys
from typing import List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import tool_git  # noqa: E402

WORKFLOWS = ".github/workflows"


def moved_since_checkout(git: tool_git.Git) -> List[str]:
    """The workflow files that differ between this checkout and main's tip now."""
    git.text("fetch", "--quiet", "--depth", "1", "origin", "main")
    return git.text("diff", "--name-only", "HEAD", "FETCH_HEAD", "--", WORKFLOWS).splitlines()


def verdict(moved: Sequence[str]) -> Tuple[int, str]:
    if moved:
        return 0, (f"::warning::main's workflows moved during the run ({', '.join(moved)}): GitHub refuses a push from the older base; "
                   "running once more from a fresh clone")
    return 1, f"::error::no file of {WORKFLOWS} moved on main during the run: the failure is the step's own, read its log"


def main() -> int:
    code, line = verdict(moved_since_checkout(tool_git.Git.here(".")))
    print(line)
    return code


if __name__ == "__main__":
    sys.exit(main())
