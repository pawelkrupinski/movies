#!/usr/bin/env python3
"""THE NO-`synchronized` RATCHET (scripts/nosync-report; the owner, 2026-12-01: "never use synchronized, at best use
ReentrantLock, ideally java.util.concurrent structures"; CLAUDE.md, "Design rules"). Every tracked .scala, .kt, .kts and
.java file -- main, test, it, testkit, itkit, the Android modules -- is counted for the monitor uses in nosync_measure.py;
the pre-push `nosync` check holds each file to test/resources/synchronized-baseline.tsv, where the limit is 0, so a row
is a use to migrate. A row ONLY FALLS: a new use, a file rising, or a file with no row using one fails the push, and no
trailer admits it. A fall must be recorded in the push making it (the fall lock).

THE ONE SLEEP RULE (the owner, 2026-12-02): `sleep-use` is held not by the baseline but by EXCEPTION ROWS,
test/resources/sleep-exceptions.tsv -- `sleep-use<TAB><file><TAB><added YYYY-MM-DD><TAB><role>: <why it sleeps><TAB><uses>`,
the design exemptions' format and lint (scripts/design-rules/exemptions.py: a dated, SPECIFIC why, the uses as its limit).
Production waits on the one adapter, tools.Sleep (its own row), handed down by the roots; every other file that sleeps,
in any tree, names why. A file sleeping with no row, or past its row, fails; a row added or loosened needs `Design: <why>`;
a fall lowers the row (or strikes it) in the push making it.

  scripts/nosync-report --check [--range A..B]...   the tree against the baseline (exit 1)
  scripts/nosync-report --update                    the baseline rewritten from the measure (refused when it would rise)
  scripts/nosync-report [--out DIR]                 the worst files, and per module totals, as markdown; DIR keeps
                                                    sync-over-limit.tsv (what scripts/ratchet-diff --measure reads)

Exit 0; 1 on a violation; 2 on an error."""
from __future__ import annotations

import dataclasses
import os
import sys
from typing import Dict, List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))  # scripts/lib
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "design-rules"))
import baseline_ratchet  # noqa: E402
import exemptions  # noqa: E402
import nosync_measure as measure  # noqa: E402
import ratchet_report_cli  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402
import trailers  # noqa: E402

BASELINE = "test/resources/synchronized-baseline.tsv"
SLEEP_EXCEPTIONS = "test/resources/sleep-exceptions.tsv"
FROZEN_KINDS = tuple(kind for kind in measure.DESIGN_KINDS if kind != measure.SLEEP_KIND)  # the baseline's `Design:` kinds
UPDATE = "scripts/nosync-report --update"
HEADER = """# THE NO-synchronized BASELINE (scripts/nosync-report --update writes it; scripts/ci/nosync_report.py holds every push to it).
# The owner, 2026-12-01: never `synchronized`; use java.util.concurrent structures (ConcurrentHashMap, queues, Atomic*
# compareAndSet), a queue drained by one writer, or at the very least a ReentrantLock held for compute only.
#   sync-use <file> <n>   the file's monitor uses: `synchronized`, `@Synchronized`, wait / notify / notifyAll
#   lock-use <file> <n>   the locks it constructs: ReentrantLock, ReentrantReadWriteLock, StampedLock
#   volatile-use, thread-new (new Thread()   likewise, one row per file (sleep-use: test/resources/sleep-exceptions.tsv)
# The limit is 0, so every row is a use to migrate. A row only falls, and a fall is recorded in the push making it
# (`scripts/nosync-report --update`). A sync-use rise is refused whatever the commit says (no trailer admits one); a
# rise of any other kind needs `Design: <why>` (a lock: why no atomic structure fits) in the commit's final trailer block."""
HINT = ("Use an atomic contract (AtomicReference updateAndGet / compareAndSet over an immutable value, ConcurrentHashMap"
        " compute / merge, a queue). No trailer admits a `synchronized`; a lock needs `Design: <why no atomic structure"
        " fits>` (CLAUDE.md, \"No `synchronized`\").")
SPEC = baseline_ratchet.Spec(
    title="NO-SYNCHRONIZED", tool="nosync", baseline=BASELINE, header=HEADER, hint=HINT, update_command=UPDATE,
    held_rows="files still using a monitor", trailers={"Synchronized": (measure.KIND,), "Design": FROZEN_KINDS},  # "Synchronized" is never read: nothing admits a rise
    held=lambda part: True)
DESIGN_SPEC = dataclasses.replace(SPEC, trailers={"Design": FROZEN_KINDS})  # the kinds a trailer may admit
LIMIT: Dict[str, float] = {kind: 0.0 for kind in measure.KINDS}


def module_of(path: str) -> str:
    """The top-level directory (the sbt or Gradle module) of a source path."""
    return path.split("/", 1)[0]


def totals(rows: Sequence[measure.Row]) -> Dict[str, int]:
    out: Dict[str, int] = {}
    for _, path, count in rows:
        out[module_of(path)] = out.get(module_of(path), 0) + count
    return out


def refused_rises(spec: baseline_ratchet.Spec, current: baseline_ratchet.Rows, ranges: List[str]) -> List[str]:
    """What the pushed ranges raised in the baseline file itself: no trailer admits a rise, so each is a refusal."""
    now = baseline_ratchet.baseline_rows(spec)
    out: List[str] = []
    for rng in ranges:
        old_text = trailers.text_at(rng.split("..")[0], spec.baseline)
        if old_text and now:
            out += baseline_ratchet.growth(spec, (measure.KIND,), baseline_ratchet.parse(old_text), now, baseline_ratchet.Renames())
    return out


def sleep_problems(current: baseline_ratchet.Rows, ranges: List[str], root: str = ".") -> List[str]:
    """THE ONE SLEEP RULE's verdict: each sleeping file against its exception row (none, past it, below it, stale), each
    row's date and why, and a row added or loosened in `ranges` without `Design:`."""
    measured = {(kind, key): value for (kind, key), value in current.items() if kind == measure.SLEEP_KIND}
    text = exemptions.text_of(root, SLEEP_EXCEPTIONS)
    limits = exemptions.limits(text)
    out = [f"{kind} {key}: {baseline_ratchet.show(value)} use(s) with no row in {SLEEP_EXCEPTIONS} -- take the root's "
           f"`sleep` (tools.Sleep), wait on an event, or add a dated row saying why"
           for (kind, key), value in sorted(measured.items()) if (kind, key) not in limits]
    out += [f"{kind} {key}: not a {measure.SLEEP_KIND} row" for kind, key in sorted(limits) if kind != measure.SLEEP_KIND]
    out += exemptions.limit_problems({k: v for k, v in limits.items() if k[0] == measure.SLEEP_KIND}, measured)
    return out + exemptions.problems(root, ranges, {"Design": (measure.SLEEP_KIND,)}, SLEEP_EXCEPTIONS)


def check(current: baseline_ratchet.Rows, ranges: List[str]) -> bool:
    """The engine's verdict (a use past its row, a file with no row, an unrecorded fall), the baseline's own rise, and
    the sleep rule's."""
    sleeps = sleep_problems(current, ranges)
    if sleeps:
        print(f"THE SLEEP RULE ({SLEEP_EXCEPTIONS}) refuses:")
        print("\n".join(f"  - {s}" for s in sleeps))
    ok = baseline_ratchet.check(SPEC, current, []) and not sleeps  # no ranges: the trailer rule is applied below, per kind
    baseline = baseline_ratchet.baseline_rows(SPEC) or {}
    ok = not baseline_ratchet.ranges_refused(DESIGN_SPEC, ranges, baseline, baseline_ratchet.Renames()) and ok  # every kind but sync-use: `Design:`
    risen = refused_rises(SPEC, current, ranges)
    if risen:
        print(f"{SPEC.baseline} ROSE in the pushed range -- no trailer admits a `synchronized`:")
        print("\n".join(f"  - {r}" for r in risen))
    return ok and not risen


def update(current: baseline_ratchet.Rows) -> bool:
    """Record the measure unless it would raise the baseline (a first recording writes freely)."""
    old = baseline_ratchet.baseline_rows(SPEC)
    rises = baseline_ratchet.growth(SPEC, (measure.KIND,), old, current, baseline_ratchet.Renames()) if old else []
    if rises:
        print("nosync: refusing to record a rise -- no trailer admits one; remove the use:", file=sys.stderr)
        print("\n".join(f"  - {r}" for r in rises), file=sys.stderr)
        return False
    return baseline_ratchet.update_saying_rises(SPEC, current)  # a lock-use rise is said: it needs `Design:`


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
