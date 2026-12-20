#!/usr/bin/env python3
"""THE ONE SLEEP RULE (the owner, 2026-12-02; run by `scripts/nosync-report --check`, the pre-push `nosync` check):
every JVM source that sleeps -- `Thread.sleep` called or passed, `TimeUnit.X.sleep(…)`, in ANY tree (main, test, it,
page, fixtures, testkit, Android, the build; counted by scripts/ci/nosync_measure.py's `sleep-use`) -- has an EXCEPTION
ROW in test/resources/sleep-exceptions.tsv, in the design exemptions' format and lint (exemptions.py):

  sleep-use<TAB><file><TAB><added YYYY-MM-DD><TAB><role>: <why it sleeps><TAB><uses>

Production waits on the one adapter, tools.Sleep (its own row), which the composition roots hand down, or on an event (a
scheduler's tick, a latch, a queue). A file sleeping with no row, or past its row, fails; a fall must lower its row (or
strike it) in the push making it; a row added or loosened lands only with `Design: <why>` in the commit's final trailer
block.

  sleep_rule.py --check [--range A..B]...   the tree against the rows (exit 1)

Exit 0; 1 on a violation; 2 on an error."""
from __future__ import annotations

import argparse
import os
import sys
from typing import Dict, List, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "ci"), os.path.join(os.path.dirname(HERE), "lib"), os.path.join(os.path.dirname(HERE), "ratchets_lib")]
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
import exemptions  # noqa: E402
from ratchets import nosync_measure as measure  # noqa: E402
import table_files  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402

TABLE = "test/resources/sleep-exceptions.tsv"
KIND = measure.SLEEP_KIND
Measured = Dict[Tuple[str, str], float]


def measured(sources: Dict[str, str]) -> Measured:
    """Each sleeping file's uses, keyed as its row is: (`sleep-use`, path)."""
    return {(KIND, path): float(n) for path, text in sorted(sources.items()) if (n := measure.count_of(KIND, path, text))}


EXCEPTIONS = exemptions.Table(
    TABLE, trailers={"Design": (KIND,)},
    unlisted=(f"use(s) with no row in {TABLE} -- take the root's `sleep` (tools.Sleep), wait on an event, or add a dated"
              " row saying why"))


CONCURRENCY_TABLE = "test/resources/concurrency-exceptions.tsv"
CONCURRENCY_KINDS = (measure.LOCK_KIND, measure.VOLATILE_KIND, measure.THREAD_KIND)
# THE CONCURRENCY EXCEPTIONS (the owner, 2026-12-16: "fix all or exempt with reason"): a lock, a `@volatile` or a `new Thread`
# kept on purpose, a dated row with its specific why and its uses as its limit. The nosync ratchet
# (scripts/ci/nosync_report.py) leaves its keys to this table and holds each to its limit, and no trailer adds a lock-use,
# volatile-use or thread-new row to synchronized-baseline.tsv any more: a new one is replaced by an atomic structure, or kept
# here under `Design: <why>`. This rule checks the rows themselves (concurrency_problems): date, specific why, trailer.
CONCURRENCY = exemptions.Table(CONCURRENCY_TABLE, trailers={"Design": CONCURRENCY_KINDS},
                               standing="Locks, volatiles and hand-made threads kept as exceptions")


def problems(files: tool_files.Files, uses: Measured, ranges: List[str], root: str = ".") -> List[str]:
    """Why the rows refuse the tree (exemptions.refusals, the one exception check): a sleeping file with no row, one past
    or below its row, a stale row, a row that is not a sleep's, a row's date or why, and a row added or loosened in
    `ranges` without `Design:`."""
    return exemptions.refusals(EXCEPTIONS, table_files.text_of(files, root, TABLE), uses, ranges)


def concurrency_problems(files: tool_files.Files, ranges: List[str], root: str = ".") -> List[str]:
    """Why the concurrency exceptions' rows do not hold by themselves (their limits are the nosync ratchet's): a row's date or
    why, a row of another kind, a row added or loosened in `ranges` without `Design:`."""
    return exemptions.refusals(CONCURRENCY, table_files.text_of(files, root, CONCURRENCY_TABLE), {}, ranges, lambda _: False)


def check(files: tool_files.Files, uses: Measured, ranges: List[str]) -> bool:
    found = problems(files, uses, ranges) + concurrency_problems(files, ranges)
    if found:
        print(f"THE SLEEP RULE ({TABLE}, and {CONCURRENCY_TABLE}'s rows) refuses:")
        print("\n".join(f"  - {p}" for p in found))
        return False
    print(f"sleep rule: every sleep has its row in {TABLE} ({len(uses)} files)")
    return True


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(prog="sleep-rule", description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--range", action="append", default=[])
    args, _ = parser.parse_known_args(argv)  # the nosync report's own flags (--update, --out) pass through it
    files, git = tool_files.Files.here(), tool_git.Git.here()  # the composition root: the checkout it runs in
    try:
        uses = measured({p: files.read_text(p) for p in git.lines("ls-files") if measure.holds(p)})
        return 0 if not args.check or check(files, uses, args.range) else 1
    except (OSError, ValueError, tool_git.Failed) as e:
        print(f"sleep-rule: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
