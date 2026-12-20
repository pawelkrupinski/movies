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
  the migrated tools' files, held with NO row (a trailer admits none)          migrated.py
  every family of implementations (a Protocol or ABC and the classes reaching it, the self-tests' too) past the design rules'
  `family-score`, its score and smell components, a rise refused outright       scripts/lib/family_measure/families.py

  scripts/py-quality-report --families [--out DIR]   the families alone, ranked (scripts/family-report --language py)"""
from __future__ import annotations

import argparse
import ast
import os
import sys
from dataclasses import dataclass
from typing import Dict, List, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "ci"))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "ratchets_lib"))
from processes import machine  # noqa: E402
import clones  # noqa: E402
from code_tools import quality_report  # noqa: E402
import functions  # noqa: E402
import imports  # noqa: E402
import migrated  # noqa: E402
import pyright  # noqa: E402
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
from family_measure import family_rows, python_families  # noqa: E402
import py_quality_ratchet  # noqa: E402
import design_rules  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ROOTS = ("scripts", ".github/scripts", "infra/bin", "infra/nix/bin", "infra/nix/files", "android/scripts", "ios/scripts")
# the limits are the design rules table's (test/resources/design-rules.tsv: one table for every language)
TABLE = design_rules.load(os.path.dirname(os.path.dirname(HERE)))
LIMITS: Tuple[Tuple[str, float], ...] = (
    *((kind, TABLE.limit(kind)) for kind in ("cognitive", "cyclomatic", "inner-defs", "method-lines", "file-lines")),
    ("copies", 0), ("clone-tokens", clones.MIN_TOKENS), ("cycle", 0), (py_quality_ratchet.DEBT, 0), (py_quality_ratchet.OTHER, 0),
    ("family", TABLE.limit("family-score")), *((kind, 0.0) for kind in family_rows.COMPONENTS))
FAMILY_LIMITS = family_rows.limits_of(TABLE.limits)
Row = Tuple[str, str, float]
Tokens = Dict[str, List[clones.Token]]
Measured = Dict[str, List[functions.Function]]


def is_python(tree: "Tree", path: str) -> bool:
    if path.endswith(".py"):
        return True
    return "." not in os.path.basename(path) and python_shebang(tree.first_line(path))


def python_shebang(first: bytes) -> bool:
    """Whether a file's first line is a `#!` line naming python."""
    return first.startswith(b"#!") and b"python" in first


def first_line(files: Files, root: str, path: str) -> bytes:
    """The file's first (at most 200) bytes up to the newline; none when it cannot be read."""
    try:
        return next(iter(files.lines(os.path.join(root, path), "replace")), "").encode()[:200]
    except OSError:
        return b""


def tracked(root: str) -> List[str]:
    """The files git tracks under the roots, like the js / mobile / config measures: an untracked file is a transient one
    (a script test's temp output mid-run) and made this measure fail while the script tests ran beside it."""
    command = ["git", "-C", root, "ls-files", "--", *ROOTS]
    code, out = machine.captured(command, quiet=True)
    if code != 0:
        raise RuntimeError(f"Command '{command}' returned non-zero exit status {code}.")
    return out.split("\n")


def is_file(files: Files, root: str, path: str) -> bool:
    """Whether the path is a file in the checkout (a tracked file deleted in the tree is none)."""
    return files.is_file(os.path.join(root, path))


class Tree:
    """The checkout at `root` as the measure lists it, one effect a call: the tracked files, whether one is a file, a
    file's first line."""

    def __init__(self, root: str, files: Files) -> None:
        self.root, self.files = root, files

    def tracked(self) -> List[str]:
        return tracked(self.root)

    def is_file(self, path: str) -> bool:
        return is_file(self.files, self.root, path)

    def first_line(self, path: str) -> bytes:
        return first_line(self.files, self.root, path)


def python_paths(tree: Tree) -> List[str]:
    return sorted(p for p in set(tree.tracked()) if tree.is_file(p) and is_python(tree, p))


def python_files(root: str, files: Files = Files.here()) -> List[str]:
    return python_paths(Tree(root, files))


def read_sources(root: str, paths: Sequence[str], files: Files = Files.here()) -> Dict[str, str]:  # the extractor passes none
    return {p: files.read_text(os.path.join(root, p), "replace") for p in paths}


def parse_all(sources: Dict[str, str]) -> Dict[str, ast.AST]:
    trees: Dict[str, ast.AST] = {}
    for path, text in sources.items():
        try:
            trees[path] = ast.parse(text, filename=path)
        except SyntaxError as e:
            print(f"py-quality-report: {path} does not parse ({e.msg}, line {e.lineno}): not measured", file=sys.stderr)
    return trees


def function_rows(measured: Measured) -> List[Row]:
    rows: List[Row] = []
    for path, found in sorted(measured.items()):
        for fn, key in zip(found, quality_report.numbered_keys(path, (fn.name for fn in found))):
            rows += [("cognitive", key, fn.cognitive), ("cyclomatic", key, fn.cyclomatic),
                     ("inner-defs", key, fn.inner_defs), ("method-lines", key, fn.lines)]
    return rows


def file_rows(sources: Dict[str, str], tokens: Tokens, edges: Dict[str, Set[str]]) -> List[Row]:
    rows: List[Row] = [("file-lines", p, len(text.splitlines())) for p, text in sorted(sources.items())]
    copies: Dict[str, int] = {}
    for group in clones.groups_of(tokens):
        key = "|".join(sorted({c.file for c in group.copies}))
        copies[key] = copies.get(key, 0) + len(group.copies)
    rows += [("copies", key, n) for key, n in sorted(copies.items())]
    # fan-out (collaborators only) and distance are the general rule core's (scripts/design-rules/design_check.py):
    # their rows live in test/resources/design-baseline.tsv, the fan-out limit here
    rows += [("cycle", "|".join(members), len(members)) for members in imports.cycles(edges)]
    return rows


def family_healths(p: Parsed) -> List[family_rows.Health]:
    """Every family of the Python tools and their self-tests (scripts/lib/family_measure/python_families.py), measured."""
    return python_families.measure(python_families.Sources(p.trees, p.tokens, p.edges, p.measured), {kind: TABLE.limit(kind) for kind in ("cognitive", "cyclomatic", "method-lines")})


@dataclass(frozen=True)
class Parsed:
    """What the measures read of the sources: their trees, tokens, import graph and functions' measures."""
    trees: Dict[str, ast.AST]
    tokens: Tokens
    edges: Dict[str, Set[str]]
    measured: Measured


def parsed(sources: Dict[str, str]) -> Parsed:
    trees = parse_all(sources)
    return Parsed(trees, {p: clones.tokens_of(text) for p, text in sources.items()}, imports.graph(trees),
                  {p: functions.functions(tree) for p, tree in trees.items()})


def kept_families(root: str, files: Files) -> str:
    """The families kept on purpose (test/resources/family-exceptions.tsv), its text."""
    return files.read_text_or(os.path.join(root, family_rows.EXCEPTIONS), "")


def pyright_rows(root: str, paths: List[str], typed: Optional[List[str]], baseline: baseline_ratchet.Rows,
                 disk: Files, runner: pyright.Runner) -> List[Row]:
    """Every file's strict errors -- or, with `typed` (the push's own files), those files' and the baseline's rows for
    the rest, which nothing in the push can have moved."""
    counts = pyright.errors(root, asked_files(paths, typed), machine.environment(),
                            (py_quality_ratchet.DEBT, py_quality_ratchet.OTHER), py_quality_ratchet.kind_of, disk, runner)
    return pyright_row_set(counts, typed, baseline)


def asked_files(files: List[str], typed: Optional[List[str]]) -> List[str]:
    """The files pyright is asked about: all of them, or the push's own among them."""
    return files if typed is None else [p for p in typed if p in files]


def pyright_row_set(counts: Dict[str, Dict[str, int]], typed: Optional[List[str]], baseline: baseline_ratchet.Rows) -> List[Row]:
    """The measured errors as rows, and, for a push's own files, the baseline's debt rows of the rest."""
    rows: List[Row] = [(kind, p, n) for kind, of_kind in counts.items() for p, n in sorted(of_kind.items())]
    return rows + (carried_debt(baseline, counts[py_quality_ratchet.DEBT]) if typed is not None else [])


def carried_debt(baseline: baseline_ratchet.Rows, measured: Dict[str, int]) -> List[Row]:
    """The baseline's annotation-debt rows of the files this push did not measure (the other kind's baseline holds none)."""
    return [(k, key, v) for (k, key), v in baseline.items() if k == py_quality_ratchet.DEBT and key not in measured]


def over_limit(rows: List[Row]) -> List[Row]:
    limits = dict(LIMITS)
    return [("limit", kind, value) for kind, value in LIMITS] + [r for r in rows if r[2] > limits[r[0]] or r[0] in family_rows.KINDS]


def measure(root: str, typed: Optional[List[str]], checking: bool, disk: Files, runner: pyright.Runner) -> Tuple[List[Row], Set[str], List[family_rows.Health]]:
    """The rows, and, `checking`, the migrated tools' files (migrated.py: held with no row), and the families measured."""
    files = python_files(root, disk)
    sources = read_sources(root, files, disk)
    p = parsed(sources)
    healths = family_healths(p)
    baseline = baseline_ratchet.parse(disk.read_text_or(os.path.join(root, py_quality_ratchet.BASELINE), ""))
    checkout = migrated.Checkout.of(root, disk, machine.environment())
    migrated_files: Set[str] = migrated.files(checkout, sources, p.edges) if checking else set()
    return (function_rows(p.measured) + file_rows(sources, p.tokens, p.edges)
            + family_rows.held(healths, FAMILY_LIMITS, kept_families(root, disk))
            + pyright_rows(root, files, typed, baseline, disk, runner), migrated_files, healths)


def said_families(out: str, healths: List[family_rows.Health], disk: Files) -> family_rows.Said:
    """The families written into `out` (families.md, families-explain.tsv: scripts/family-report --language py, scripts/ratchet-explain
    read them), each past the limit said on stderr."""
    said = family_rows.said(healths, FAMILY_LIMITS, "py")
    disk.write_text(os.path.join(out, "families.md"), said.report)
    disk.write_text(os.path.join(out, "families-explain.tsv"), said.explained)
    sys.stderr.write("".join(f"py-quality-report: {line}\n" for line in said.lines))
    return said


def out_directory(args: argparse.Namespace, disk: Files) -> str:
    """--out, made, or a scratch directory."""
    out = args.out or disk.make_scratch("py-quality-")
    disk.make_directories(out)
    return out


def families_report(args: argparse.Namespace, disk: Files) -> int:
    """`--families`: the families alone (no pyright), ranked, into --out or a scratch directory."""
    p = parsed(read_sources(args.root, python_files(args.root, disk), disk))
    print(said_families(out_directory(args, disk), family_healths(p), disk).report, end="")
    return 0


def write_rows(path: str, rows: List[Row], disk: Files) -> None:
    disk.write_text(path, "".join(f"{k}\t{key}\t{baseline_ratchet.show(v)}\n" for k, key, v in rows))


def read_paths(path: Optional[str], disk: Files) -> Optional[List[str]]:
    return None if path is None else paths_in(disk.read_text(path))


def paths_in(text: str) -> List[str]:
    """The paths of a --paths file: one a line, blank lines left out."""
    return [line.strip() for line in text.splitlines() if line.strip()]


def run(args: argparse.Namespace, disk: Files, runner: pyright.Runner) -> int:
    if args.tools_dir:
        print(pyright.tools_dir(machine.environment(), disk))
        return 0
    machine.enter(args.root)
    checking = args.ratchet == "check"
    rows, migrated_files, healths = measure(args.root, read_paths(args.paths, disk) if checking else None, checking, disk, runner)
    out = out_directory(args, disk)
    current = os.path.join(out, "over-limit.tsv")
    write_rows(current, over_limit(rows), disk)
    said_families(out, healths, disk)
    if args.ratchet:
        return baseline_ratchet.run(py_quality_ratchet.spec_for(migrated_files), args.ratchet, current, args.range, trailers.checkout())
    print(quality_report.markdown("Python quality report", rows, LIMITS))
    return 0


def main(argv: List[str], disk: Files, runner: pyright.Runner) -> int:
    parser = argparse.ArgumentParser(prog="py-quality-report", description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    quality_report.ratchet_arguments(parser)
    parser.add_argument("--paths")
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(HERE)))
    parser.add_argument("--tools-dir", action="store_true")
    parser.add_argument("--families", action="store_true")
    try:
        args = parser.parse_args(argv)
        return families_report(args, disk) if args.families else run(args, disk, runner)
    except pyright.ToolMissing as e:
        print(f"py-quality-report: {e}", file=sys.stderr)
        return 2
    except (OSError, RuntimeError, ValueError) as e:
        print(f"py-quality-report: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here(), pyright.system_runner()))
