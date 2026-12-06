#!/usr/bin/env python3
# Purpose: Warns about a design doc's cost or benefit estimate that names no probe command within a few lines (CLAUDE.md, "Checkable estimates")
"""CHECKABLE ESTIMATES (the owner, 2026-12-03; CLAUDE.md, "Design rules"): a design doc's cost or benefit estimate names
three things beside the figure -- `probe:` (the command that measures it), `base:` (its measured base: date, sha, figure) and,
once its stage landed, the measured after. This lint finds the estimate lines of docs/design/*.md ("expect", "~N MB", "saves",
"N% faster") with no `probe:` within WINDOW lines either side, so a figure nobody can re-measure is seen before it is believed.

WARN ONLY: every finding is printed, the exit status is 0 (the owner's order, 2026-12-03: warn first). A line with a probe
reference is the doc's own answer, an estimate it cannot probe says `probe: <command>, base: not yet measured`.

usage: estimate_lint.py [--root DIR] [FILE ...]   (default: every docs/design/*.md under the root, the checkout this script is in)
"""

from __future__ import annotations

import argparse
import os
import re
import sys
from typing import List, NamedTuple, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from seams.tool_files import Files  # noqa: E402

WINDOW = 3
DESIGN_DIRECTORY = "docs/design"
UNIT = r"(?:[KMG]B|ms|µs|s|min|h|%|x|GB/day|MB/tick)"
ESTIMATE = re.compile(
    rf"(?:\bexpect(?:s|ed|ing)?\b|\bsaves?\b|\bsaving\b|~\s?\d[\d.,]*\s?{UNIT}(?![\w])|\d+\s?%\s+(?:faster|fewer|less|cheaper|smaller)"
    r"|\bestimate[ds]?\b)", re.IGNORECASE)
PROBE = re.compile(r"\bprobe:", re.IGNORECASE)


class Finding(NamedTuple):
    path: str
    line: int
    text: str


def findings(path: str, text: str) -> List[Finding]:
    """Each estimate line of `text` with no `probe:` reference on it or within WINDOW lines either side (pure)."""
    lines = text.splitlines()
    probed = [i for i, line in enumerate(lines) if PROBE.search(line)]
    return [Finding(path, i + 1, line.strip()) for i, line in enumerate(lines)
            if ESTIMATE.search(line) and not any(abs(i - p) <= WINDOW for p in probed)]


def design_docs(files: Files, root: str) -> List[str]:
    return [os.path.join(DESIGN_DIRECTORY, name) for name in files.list(os.path.join(root, DESIGN_DIRECTORY), ".md")]


def lint_paths(files: Files, root: str, paths: Sequence[str]) -> List[Finding]:
    """The findings of `paths` (default: every design doc) read through `files`."""
    return [f for path in paths or design_docs(files, root) for f in findings(path, files.read_text(os.path.join(root, path)))]


def report(found: Sequence[Finding]) -> str:
    lines = [f"{f.path}:{f.line}: estimate with no `probe:` within {WINDOW} lines: {f.text[:100]}" for f in found]
    lines.append(f"estimate_lint: {len(found)} warning(s) (warn only; CLAUDE.md, \"Checkable estimates\")")
    return "\n".join(lines)


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(description="Warns about design-doc estimates with no probe reference.")
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
    parser.add_argument("paths", nargs="*")
    args = parser.parse_args(argv)
    print(report(lint_paths(Files.here(), args.root, args.paths)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
