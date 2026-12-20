#!/usr/bin/env python3
# Purpose: The checkable-estimates ratchet: a design doc's cost or benefit estimate that names no probe command within a few lines is frozen in a baseline that only falls, and a new one is refused (CLAUDE.md, "Checkable estimates")
"""CHECKABLE ESTIMATES (the owner, 2026-12-03; CLAUDE.md, "Design rules"): a design doc's cost or benefit estimate names
three things beside the figure -- `probe:` (the command that measures it), `base:` (its measured base: date, sha, figure) and,
once its stage landed, the measured after. This lint finds the estimate lines of docs/design/*.md ("expect", "~N MB", "saves",
"N% faster") with no `probe:` within WINDOW lines either side, so a figure nobody can re-measure is seen before it is believed.

A RATCHET since 2026-12-06 (the owner, "3 yes"; it warned from 2026-12-03). Each estimate with no probe is a row of
test/resources/estimate-baseline.tsv, `estimate<TAB><doc>:<hash of its text><TAB><how many such lines>`, keyed by the line's
TEXT (whitespace folded), never its number, so editing or moving a paragraph churns nothing. Limit 0: every row is an estimate
to give a probe. A NEW estimate with no probe, or a frozen one whose text changed without gaining a probe, is a row with no
baseline row and fails the push, and no trailer admits it; a probe added to a frozen one is a fall, recorded in the push making
it (`scripts/ci/estimate_lint.py --update`, the fall lock). A line with a probe reference is the doc's own answer, an
estimate it cannot probe says `probe: <command>, base: not yet measured`.

usage: estimate_lint.py [--check [--range A..B]... | --update] [--root DIR] [FILE ...]
  no flag: every finding, then the count (exit 0); default files: every docs/design/*.md under the root, the checkout this
  script is in. --check holds the checkout (the current directory) to the baseline (exit 1); --update records it, refusing a rise.
"""

from __future__ import annotations

import argparse
import hashlib
import os
import re
import sys
from typing import Dict, List, NamedTuple, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
from code_tools import quality_report  # noqa: E402
from seams.tool_files import Files  # noqa: E402

WINDOW = 3
DESIGN_DIRECTORY = "docs/design"
UNIT = r"(?:[KMG]B|ms|µs|s|min|h|%|x|GB/day|MB/tick)"
ESTIMATE = re.compile(
    rf"(?:(?<!nothing\s)(?<!nobody\s)\bexpect(?:s|ing)?\b|\bexpected\s+(?:saving|cost|gain|win|reduction|speed-?up|improvement|to\s+(?:save|cut|drop|fall|rise|cost|take))\b"
    rf"|\bsaves?\b|\bsaving\b(?!\s+and\s+restor)|~\s?\d[\d.,]*\s?{UNIT}(?![\w])|\d+\s?%\s+(?:faster|fewer|less|cheaper|smaller)"
    r"|\bestimate[ds]?\b)", re.IGNORECASE)
TABLE_SEPARATOR = re.compile(r"^\s*\|?[\s:|-]*-[\s:|-]*\|[\s:|-]*$")  # the `|---|---|` line under a Markdown table's header
PROBE = re.compile(r"\bprobe:", re.IGNORECASE)
KIND = "estimate"
BASELINE = "test/resources/estimate-baseline.tsv"
UPDATE = "scripts/ci/estimate_lint.py --update"
HEADER = """# THE CHECKABLE-ESTIMATES BASELINE (scripts/ci/estimate_lint.py --update writes it; the pre-push `estimates` check holds every push to it).
# The owner, 2026-12-03, ratcheted 2026-12-06: a design doc's cost or benefit estimate names its `probe:` (the command that
# measures it) within 3 lines. Each row is an estimate that does not yet:
#   estimate <doc>:<hash of the line's text> <n>   n lines of that text in the doc (whitespace folded; the line number is no part of the key)
# The limit is 0: every row is an estimate to give a probe (`probe: <command>, base: not yet measured` will do). A row only
# falls; adding a probe is a fall, recorded in the push making it. A new estimate with no probe is refused, and no trailer admits one."""
HINT = ("Add `probe: <command>, base: <date, sha, figure>` (or `base: not yet measured`) within 3 lines of the estimate;"
        " never invent a figure (CLAUDE.md, \"Checkable estimates\"). No trailer admits an estimate with no probe.")
SPEC = baseline_ratchet.Spec(
    title="CHECKABLE ESTIMATES", tool="estimates", baseline=BASELINE, header=HEADER, hint=HINT, update_command=UPDATE,
    held_rows="estimates with no probe", trailers={}, unadmitted=(KIND,), held=lambda part: True)


class Finding(NamedTuple):
    path: str
    line: int
    text: str


def findings(path: str, text: str) -> List[Finding]:
    """Each estimate line of `text` with no `probe:` reference on it or within WINDOW lines either side (pure)."""
    lines = text.splitlines()
    probed = [i for i, line in enumerate(lines) if PROBE.search(line)]
    return [Finding(path, i + 1, line.strip()) for i, line in enumerate(lines)
            if ESTIMATE.search(line) and not table_header(lines, i) and not any(abs(i - p) <= WINDOW for p in probed)]


def table_header(lines: Sequence[str], i: int) -> bool:
    """Whether line `i` is a Markdown table's header row (the next line is the separator): a column named `Estimate` is no estimate."""
    return lines[i].lstrip().startswith("|") and i + 1 < len(lines) and bool(TABLE_SEPARATOR.match(lines[i + 1]))


def design_docs(files: Files, root: str) -> List[str]:
    return [os.path.join(DESIGN_DIRECTORY, name) for name in files.list(os.path.join(root, DESIGN_DIRECTORY), ".md")]


def lint_paths(files: Files, root: str, paths: Sequence[str]) -> List[Finding]:
    """The findings of `paths` (default: every design doc) read through `files`."""
    return [f for path in paths or design_docs(files, root) for f in findings(path, files.read_text(os.path.join(root, path)))]


def text_hash(text: str) -> str:
    """A line's identity: its text with whitespace folded, so a move or a reflow of the doc around it changes nothing."""
    return hashlib.sha1(" ".join(text.split()).encode("utf-8")).hexdigest()[:10]


def rows(found: Sequence[Finding]) -> baseline_ratchet.Rows:
    """What the baseline freezes (pure): the limit, and per doc and text hash the count of its probe-less estimate lines."""
    counts: Dict[str, int] = {}
    for f in found:
        key = f"{f.path}:{text_hash(f.text)}"
        counts[key] = counts.get(key, 0) + 1
    current: baseline_ratchet.Rows = {("limit", KIND): 0.0}
    current.update({(KIND, key): float(n) for key, n in counts.items()})
    return current


def report(found: Sequence[Finding]) -> str:
    lines = [f"{f.path}:{f.line}: estimate with no `probe:` within {WINDOW} lines: {f.text[:100]}" for f in found]
    lines.append(f"estimate_lint: {len(found)} warning(s) (a ratchet: --check; CLAUDE.md, \"Checkable estimates\")")
    return "\n".join(lines)


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(description="Holds design-doc estimates with no probe reference to a baseline that only falls.")
    quality_report.ratchet_arguments(parser)
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
    parser.add_argument("paths", nargs="*")
    args = parser.parse_args(argv)
    found = lint_paths(Files.here(), args.root, args.paths)
    if args.ratchet == "update":
        return int(not baseline_ratchet.update_saying_rises(SPEC, rows(found), trailers.checkout().files))
    if args.ratchet == "check":
        return int(not baseline_ratchet.check(SPEC, rows(found), args.range, trailers.checkout()))
    print(report(found))
    return 0


if __name__ == "__main__":
    sys.exit(main())
