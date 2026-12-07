#!/usr/bin/env python3
"""THE PYTHON QUALITY REPORT (scripts/py-quality-report): the Scala and JS/TS code-quality measures (CLAUDE.md, "Code
quality ratchets") taken over the repository's Python tools -- every `.py` and extension-less Python tool under scripts/,
.github/scripts/, infra/bin/, infra/nix/bin/, infra/nix/files/, android/scripts/ and ios/scripts/ -- and GATED by THE PYTHON QUALITY RATCHET (scripts/ci/py_quality_ratchet.py, the pre-push
`pyquality` check) against test/resources/py-quality-baseline.tsv:

  scripts/py-quality-report --check [--range A..B]... [--paths FILE]   held rows against the baseline (exit 1 past it);
                                     --paths (the push's changed paths, one a line) type-checks only those files
  scripts/py-quality-report --update                the baseline rewritten from the measure (falls recorded; a rise is
                                                    committed with its kind's trailer)
  scripts/py-quality-report [--out DIR]             the worst rows as markdown; DIR keeps over-limit.tsv too
  scripts/py-quality-report --tools-dir             where the pinned pyright lives (installed or not)

The measures (stdlib `ast` and `tokenize`, and pyright from scripts/py-quality's lock):
  cognitive <= 10, cyclomatic <= 10, inner defs <= 2, function <= 50 lines   functions.py
  file <= 500 lines; clone groups of 50+ tokens                               clones.py
  no import cycle                                                             imports.py
  (fan-out <= 9 over COLLABORATORS, distance, layers, the data guard, the design lint and the names are the general
  rule core's, scripts/design-rules/design_check.py, held to test/resources/design-baseline.tsv)
  strict pyright errors, annotation debt (frozen rows) and every other rule (0)  pyright.py
  the migrated tools' files, held with NO row (a trailer admits none)          migrated.py"""
from __future__ import annotations

import argparse
import ast
import os
import subprocess
import sys
import tempfile
from typing import Dict, List, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "ci"))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from processes import machine  # noqa: E402
import clones  # noqa: E402
from code_tools import quality_report  # noqa: E402
import functions  # noqa: E402
import imports  # noqa: E402
import migrated  # noqa: E402
import pyright  # noqa: E402
import baseline_ratchet  # noqa: E402
import py_quality_ratchet  # noqa: E402
import rules_table  # noqa: E402

ROOTS = ("scripts", ".github/scripts", "infra/bin", "infra/nix/bin", "infra/nix/files", "android/scripts", "ios/scripts")
# the limits are the design rules table's (test/resources/design-rules.tsv: one table for every language)
TABLE = rules_table.load(rules_table.checkout_root())
LIMITS: Tuple[Tuple[str, float], ...] = (
    *((kind, TABLE.limit(kind)) for kind in ("cognitive", "cyclomatic", "inner-defs", "method-lines", "file-lines")),
    ("copies", 0), ("clone-tokens", clones.MIN_TOKENS), ("cycle", 0), (py_quality_ratchet.DEBT, 0), (py_quality_ratchet.OTHER, 0))
Row = Tuple[str, str, float]


def is_python(root: str, path: str) -> bool:
    if path.endswith(".py"):
        return True
    if "." in os.path.basename(path):
        return False
    try:
        with open(os.path.join(root, path), "rb") as f:
            first = f.readline(200)
    except OSError:
        return False
    return first.startswith(b"#!") and b"python" in first


def python_files(root: str) -> List[str]:
    # tracked files only, like the js / mobile / config measures: an untracked file is a transient one (a script test's
    # temp output mid-run) and made this measure fail while the script tests ran beside it
    listed = subprocess.run(["git", "-C", root, "ls-files", "--", *ROOTS],
                            check=True, capture_output=True, text=True).stdout.split("\n")
    return sorted(p for p in set(listed) if p and os.path.isfile(os.path.join(root, p)) and is_python(root, p))


def read_sources(root: str, paths: Sequence[str]) -> Dict[str, str]:
    out: Dict[str, str] = {}
    for p in paths:
        with open(os.path.join(root, p), encoding="utf-8", errors="replace") as f:
            out[p] = f.read()
    return out


def parse_all(sources: Dict[str, str]) -> Dict[str, ast.AST]:
    trees: Dict[str, ast.AST] = {}
    for path, text in sources.items():
        try:
            trees[path] = ast.parse(text, filename=path)
        except SyntaxError as e:
            print(f"py-quality-report: {path} does not parse ({e.msg}, line {e.lineno}): not measured", file=sys.stderr)
    return trees


def function_rows(trees: Dict[str, ast.AST]) -> List[Row]:
    rows: List[Row] = []
    for path, tree in sorted(trees.items()):
        found = functions.functions(tree)
        for fn, key in zip(found, quality_report.numbered_keys(path, (fn.name for fn in found))):
            rows += [("cognitive", key, fn.cognitive), ("cyclomatic", key, fn.cyclomatic),
                     ("inner-defs", key, fn.inner_defs), ("method-lines", key, fn.lines)]
    return rows


def file_rows(sources: Dict[str, str], trees: Dict[str, ast.AST]) -> List[Row]:
    rows: List[Row] = [("file-lines", p, len(text.splitlines())) for p, text in sorted(sources.items())]
    copies: Dict[str, int] = {}
    for group in clones.groups(sources):
        key = "|".join(sorted({c.file for c in group.copies}))
        copies[key] = copies.get(key, 0) + len(group.copies)
    rows += [("copies", key, n) for key, n in sorted(copies.items())]
    # fan-out (collaborators only) and distance are the general rule core's (scripts/design-rules/design_check.py):
    # their rows live in test/resources/design-baseline.tsv, the fan-out limit here
    rows += [("cycle", "|".join(members), len(members)) for members in imports.cycles(imports.graph(trees))]
    return rows


def pyright_rows(root: str, files: List[str], typed: Optional[List[str]], baseline: baseline_ratchet.Rows) -> List[Row]:
    """Every file's strict errors -- or, with `typed` (the push's own files), those files' and the baseline's rows for
    the rest, which nothing in the push can have moved."""
    asked = files if typed is None else [p for p in typed if p in files]
    counts = pyright.errors(root, asked, machine.environment(), (py_quality_ratchet.DEBT, py_quality_ratchet.OTHER),
                            py_quality_ratchet.kind_of)
    rows: List[Row] = [(kind, p, n) for kind, of_kind in counts.items() for p, n in sorted(of_kind.items())]
    return rows + (carried_debt(baseline, counts[py_quality_ratchet.DEBT]) if typed is not None else [])


def carried_debt(baseline: baseline_ratchet.Rows, measured: Dict[str, int]) -> List[Row]:
    """The baseline's annotation-debt rows of the files this push did not measure (the other kind's baseline holds none)."""
    return [(k, key, v) for (k, key), v in baseline.items() if k == py_quality_ratchet.DEBT and key not in measured]


def over_limit(rows: List[Row]) -> List[Row]:
    limits = dict(LIMITS)
    return [("limit", kind, value) for kind, value in LIMITS] + [r for r in rows if r[2] > limits[r[0]]]


def measure(root: str, typed: Optional[List[str]], checking: bool) -> Tuple[List[Row], Set[str]]:
    """The rows, and, `checking`, the migrated tools' files (migrated.py: held with no row)."""
    files = python_files(root)
    sources = read_sources(root, files)
    trees = parse_all(sources)
    baseline_path = os.path.join(root, py_quality_ratchet.BASELINE)
    baseline: baseline_ratchet.Rows = {}
    if typed is not None and os.path.isfile(baseline_path):
        with open(baseline_path) as f:
            baseline = baseline_ratchet.parse(f.read())
    migrated_files: Set[str] = migrated.files(root, sources, imports.graph(trees)) if checking else set()
    return function_rows(trees) + file_rows(sources, trees) + pyright_rows(root, files, typed, baseline), migrated_files


def write_rows(path: str, rows: List[Row]) -> None:
    with open(path, "w") as f:
        f.write("".join(f"{k}\t{key}\t{baseline_ratchet.show(v)}\n" for k, key, v in rows))


def read_paths(path: Optional[str]) -> Optional[List[str]]:
    if path is None:
        return None
    with open(path) as f:
        return [line.strip() for line in f if line.strip()]


def run(args: argparse.Namespace) -> int:
    if args.tools_dir:
        print(pyright.tools_dir(machine.environment()))
        return 0
    os.chdir(args.root)
    checking = args.ratchet == "check"
    rows, migrated_files = measure(args.root, read_paths(args.paths) if checking else None, checking)
    out = args.out or tempfile.mkdtemp(prefix="py-quality-")
    os.makedirs(out, exist_ok=True)
    current = os.path.join(out, "over-limit.tsv")
    write_rows(current, over_limit(rows))
    if args.ratchet:
        return baseline_ratchet.run(py_quality_ratchet.spec_for(migrated_files), args.ratchet, current, args.range)
    print(quality_report.markdown("Python quality report", rows, LIMITS))
    return 0


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(prog="py-quality-report", description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    quality_report.ratchet_arguments(parser)
    parser.add_argument("--paths")
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(HERE)))
    parser.add_argument("--tools-dir", action="store_true")
    try:
        return run(parser.parse_args(argv))
    except pyright.ToolMissing as e:
        print(f"py-quality-report: {e}", file=sys.stderr)
        return 2
    except (OSError, RuntimeError, subprocess.CalledProcessError, ValueError) as e:
        print(f"py-quality-report: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
