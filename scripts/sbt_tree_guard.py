# Purpose: Fails an sbt test run that left new files in the source tree (snapshot before, diff after; run by project/TreeGuard.scala)
"""scripts/sbt-tree-guard: A TEST RUN LEAVES THE SOURCE TREE AS IT FOUND IT (the sbt twin of run-script-tests' POLLUTE check).

    sbt-tree-guard snapshot FILE   # writes the checkout's state (run-script-tests' tree_state) to FILE
    sbt-tree-guard check FILE      # exit 1, naming every path new since FILE's snapshot (untracked or ignored)

Run from the checkout's root, by project/TreeGuard.scala as a Tests.Setup / Tests.Cleanup of each test configuration, so a
local run, scripts/sbt-warm, the pre-push hook and CI's test rows all hold it. Only NEW paths count, so a dirty checkout
before the run never fires it; an edit to a tracked file (a regenerated snapshot) is no leftover; build outputs
(target/ ...) and macOS metadata are filtered by tree_state. The incident: RecorderChainCaptureSpec and
RecorderCharsetCaptureSpec wrote captures into test/resources/fixtures/ for weeks unnoticed."""
from __future__ import annotations

import os
import subprocess
import sys
from typing import List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from script_tests.select.script_tests_tree import tree_state  # noqa: E402

NEW_KINDS = ("?? ", "!! ")


def git_here(args: Sequence[str]) -> Tuple[int, str]:
    done = subprocess.run(["git", *args], capture_output=True, text=True, check=False)
    return done.returncode, done.stdout


def new_paths(before: Sequence[str], after: Sequence[str]) -> List[str]:
    """The untracked or ignored paths of `after` that `before` did not have."""
    old = set(before)
    return [line[3:] for line in after if line not in old and line[:3] in NEW_KINDS]


def main(argv: Sequence[str]) -> int:
    if len(argv) != 2 or argv[0] not in ("snapshot", "check"):
        print(__doc__, file=sys.stderr)
        return 64
    mode, snapshot = argv
    state = tree_state(git_here)
    if mode == "snapshot":
        with open(snapshot, "w", encoding="utf-8") as f:
            f.write("\n".join(state) + "\n")
        return 0
    with open(snapshot, encoding="utf-8") as f:
        before = f.read().splitlines()
    left = new_paths(before, state)
    if not left:
        return 0
    print(f"sbt-tree-guard: the test run left {len(left)} path(s) in the source tree (a test writes to a temp directory, "
          "never the checkout):", file=sys.stderr)
    for path in left:
        print(f"    {path}", file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
