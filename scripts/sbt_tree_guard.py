# Purpose: Fails an sbt test run that left new files in the source tree (snapshot before, diff after; run by project/TreeGuard.scala)
"""scripts/sbt-tree-guard: A TEST RUN LEAVES THE SOURCE TREE AS IT FOUND IT (the sbt twin of run-script-tests' POLLUTE check).

    sbt-tree-guard snapshot FILE   # writes the checkout's state (run-script-tests' tree_state) to FILE
    sbt-tree-guard check FILE      # exit 1, naming every path new since FILE's snapshot (untracked or ignored)

A checkout git cannot read is exit 2, never an empty state: an empty snapshot blames the run for every path already there.

Run from the checkout's root, by project/TreeGuard.scala as a Tests.Setup / Tests.Cleanup of each test configuration, so a
local run, scripts/sbt-warm, the pre-push hook and CI's test rows all hold it. Only NEW paths count, so a dirty checkout
before the run never fires it; an edit to a tracked file (a regenerated snapshot) is no leftover; build outputs
(target/ ...) and macOS metadata are filtered by tree_state. The incident: RecorderChainCaptureSpec and
RecorderCharsetCaptureSpec wrote captures into test/resources/fixtures/ for weeks unnoticed."""
from __future__ import annotations

import os
import re
import sys
from typing import Callable, List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from script_tests.select.script_tests_changed import Git as GitRun  # noqa: E402
from script_tests.select.script_tests_tree import tree_state  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_git import Git  # noqa: E402

NEW_KINDS = ("?? ", "!! ")
# WHERE A TEST JVM WRITES, and nobody else does. The guard cannot tell which process made a path (precheck runs script
# tests, fetch-gitops and the python tools in the same checkout beside sbt: their scripts/**/__pycache__ and
# infra/kubernetes/ are no test's), so it judges only the places no other known writer touches: the forks' working
# directory, the checkout's ROOT (a stray log, a crash dump, a `logs/`), and the source roots of test code and fixtures
# (RecorderChainCaptureSpec wrote test/resources/fixtures/).
TEST_ROOTS = re.compile(r"^(test/|(testkit|itkit)/|([^/]+/)?src/(test|it|page)/|[^/]+/src/(test|it|page)/)")


def test_owned(path: str) -> bool:
    return "/" not in path.rstrip("/") or TEST_ROOTS.match(path) is not None


def new_paths(before: Sequence[str], after: Sequence[str]) -> List[str]:
    """The untracked or ignored paths of `after`, in a place only a test JVM writes, that `before` did not have."""
    old = set(before)
    return [line[3:] for line in after if line not in old and line[:3] in NEW_KINDS and test_owned(line[3:])]


def main(argv: Sequence[str], git: GitRun, files: Files,
         err: Callable[[str], None]) -> int:
    if len(argv) != 2 or argv[0] not in ("snapshot", "check"):
        err(__doc__ or "")
        return 64
    mode, snapshot = argv
    state = tree_state(git)
    if mode == "snapshot":
        files.write_text(snapshot, "\n".join(state) + "\n")
        return 0
    left = new_paths(files.read_text(snapshot).splitlines(), state)
    if left:
        err(f"sbt-tree-guard: the test run left {len(left)} path(s) in the source tree (a test writes to a temp "
            "directory, never the checkout):\n" + "".join(f"    {path}\n" for path in left))
    return 1 if left else 0


def checkout_git(git: Git) -> GitRun:
    def run(args: Sequence[str]) -> Tuple[int, str]:
        done = git.call(*args, quiet=True)
        if done.code != 0:
            sys.stderr.write(f"sbt-tree-guard: git {args[0]} failed ({done.code}): {done.stderr}")
            sys.exit(2)
        return done.code, done.stdout
    return run


def entry() -> int:
    def err(text: str) -> None:
        sys.stderr.write(text)

    return main(sys.argv[1:], checkout_git(Git.here()), Files(LocalDisk(), os.getcwd()), err)


if __name__ == "__main__":
    sys.exit(entry())
