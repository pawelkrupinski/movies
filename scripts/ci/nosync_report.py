#!/usr/bin/env python3
"""THE NO-`synchronized` RATCHET (scripts/nosync-report; the owner, 2026-12-01: "never use synchronized, at best use
ReentrantLock, ideally java.util.concurrent structures"; CLAUDE.md, "Design rules"). Every tracked .scala, .kt, .kts and
.java file -- main, test, it, testkit, itkit, the Android modules -- is counted for the monitor uses in nosync_measure.py;
the pre-push `nosync` check holds each file to test/resources/synchronized-baseline.tsv, where the limit is 0, so a row
is a use to migrate. A row ONLY FALLS: a new use, a file rising, or a file with no row using one fails the push, and no
trailer admits it. A fall must be recorded in the push making it (the fall lock).

`sleep-use` is measured here and held by THE ONE SLEEP RULE (scripts/design-rules/sleep_rule.py: exception rows in
test/resources/sleep-exceptions.tsv), which `scripts/nosync-report --check` runs after this.

  scripts/nosync-report --check [--range A..B]...   the tree against the baseline (exit 1)
  scripts/nosync-report --update                    the baseline rewritten from the measure (refused when it would rise)
  scripts/nosync-report [--out DIR]                 the worst files, and per module totals, as markdown; DIR keeps
                                                    sync-over-limit.tsv (what scripts/ratchet-diff --measure reads)

Exit 0; 1 on a violation; 2 on an error."""
from __future__ import annotations

import os
import sys
from typing import Dict, List, Sequence

sys.path[:0] = [os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), name) for name in ("lib", "ratchets_lib")]  # scripts/lib, the library path
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
from ratchets import nosync_measure as measure  # noqa: E402
import ratchet_report_cli  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402

BASELINE = "test/resources/synchronized-baseline.tsv"
# THE CONCURRENCY EXCEPTIONS (2026-12-16): a lock, volatile or thread kept on purpose, held to its row's limit here; the
# rows' date, why and `Design:` trailer are scripts/design-rules/sleep_rule.py's CONCURRENCY check (scripts/nosync-report --check)
CONCURRENCY_EXCEPTIONS = "test/resources/concurrency-exceptions.tsv"
FROZEN_KINDS = tuple(kind for kind in measure.DESIGN_KINDS if kind != measure.SLEEP_KIND)  # the baseline's kinds once under `Design:`
UPDATE = "scripts/nosync-report --update"
HEADER = """# THE NO-synchronized BASELINE (scripts/nosync-report --update writes it; scripts/ci/nosync_report.py holds every push to it).
# The owner, 2026-12-01: never `synchronized`; use java.util.concurrent structures (ConcurrentHashMap, queues, Atomic*
# compareAndSet), a queue drained by one writer, or at the very least a ReentrantLock held for compute only.
#   sync-use <file> <n>   the file's monitor uses: `synchronized`, `@Synchronized`, wait / notify / notifyAll
#   lock-use <file> <n>   the locks it constructs: ReentrantLock, ReentrantReadWriteLock, StampedLock
#   unexplained-suppression <file> <n>   an `@unused` / `@nowarn` in production Scala with no why comment beside it (2026-12-09; limit 0, no row, no trailer)
#   volatile-use, thread-new (new Thread( or Thread.ofPlatform / ofVirtual / startVirtualThread), thread-local (ThreadLocal, InheritableThreadLocal, DynamicVariable: pass the value down)   likewise, one row per file (sleep-use: test/resources/sleep-exceptions.tsv)
# The limit is 0, so every row is a use to migrate. A row only falls, and a fall is recorded in the push making it
# (`scripts/nosync-report --update`). NO trailer adds or raises a row (sync-use and thread-local since 2026-12-07, the
# rest since 2026-12-16: "fix all or exempt with reason"): a lock, a volatile or a hand-made thread kept on purpose is a
# dated row of test/resources/concurrency-exceptions.tsv (`Design: <why no atomic structure fits>`), which holds its key instead."""
HINT = ("Use an atomic contract (AtomicReference updateAndGet / compareAndSet over an immutable value, ConcurrentHashMap"
        " compute / merge, a queue). No trailer admits a `synchronized` or a ThreadLocal (pass the value down), nor a lock, a"
        " volatile or a `new Thread`: one kept on purpose is a dated row of test/resources/concurrency-exceptions.tsv saying why no"
        " atomic structure fits (`Design: <why>`; CLAUDE.md, \"No `synchronized`\").")
SPEC = baseline_ratchet.Spec(
    title="NO-SYNCHRONIZED", tool="nosync", baseline=BASELINE, header=HEADER, hint=HINT, update_command=UPDATE,
    held_rows="files still using a monitor", trailers={"Design": FROZEN_KINDS},
    unadmitted=(measure.KIND, measure.THREAD_LOCAL_KIND, measure.UNEXPLAINED_KIND, measure.LOCK_KIND, measure.VOLATILE_KIND, measure.THREAD_KIND),  # no trailer admits any rise (2026-12-16)
    held=lambda part: True, exceptions=CONCURRENCY_EXCEPTIONS)
LIMIT: Dict[str, float] = {kind: 0.0 for kind in measure.KINDS}


def module_of(path: str) -> str:
    """The top-level directory (the sbt or Gradle module) of a source path."""
    return path.split("/", 1)[0]


def totals(rows: Sequence[measure.Row]) -> Dict[str, int]:
    out: Dict[str, int] = {}
    for _, path, count in rows:
        out[module_of(path)] = out.get(module_of(path), 0) + count
    return out


def check(current: baseline_ratchet.Rows, ranges: List[str]) -> bool:
    """The engine's verdict: a use past its row, a file with no row, an unrecorded fall, a kind's rise without its trailer
    and a sync-use rise (no trailer admits one)."""
    return baseline_ratchet.check(SPEC, current, ranges, trailers.checkout())


def update(current: baseline_ratchet.Rows) -> bool:
    """Record the measure unless it would raise the baseline's sync-use (a first recording writes freely)."""
    return baseline_ratchet.update_saying_rises(SPEC, current, trailers.checkout().files)  # a rise is refused: a kept one is a concurrency-exceptions row


def markdown(rows: Sequence[measure.Row]) -> str:
    lines = ["# No-synchronized report", ""]
    for kind in measure.KINDS:
        of_kind = [r for r in rows if r[0] == kind]
        lines += [f"## {kind}: {sum(r[2] for r in of_kind)} in {len(of_kind)} files", ""]
        lines += [f"- {module}: {count}" for module, count in sorted(totals(of_kind).items())] + [""]
    lines += ["## Worst files", ""] + [f"- {kind} `{path}`: {count}" for kind, path, count in sorted(rows, key=lambda r: -r[2])[:15]]
    return "\n".join(lines) + "\n"


def main(argv: List[str]) -> int:
    args = ratchet_report_cli.parse("nosync-report", __doc__ or "", ["jvm"], argv)
    files, git = tool_files.Files.here(), tool_git.Git.here()  # the composition root: the checkout it runs in
    try:
        rows = measure.rows(ratchet_report_cli.sources(git, files, measure.holds))
        current = ratchet_report_cli.over_limit(rows, LIMIT)
        if args.out:
            ratchet_report_cli.write_over_limit(files, args.out, "sync", SPEC, current)
        if args.ratchet == "update":
            return int(not update(current))
        if args.ratchet == "check":
            return int(not check(current, args.range))
        print(markdown(rows))
        return 0
    except (OSError, ValueError, tool_git.Failed) as e:
        print(f"nosync-report: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
