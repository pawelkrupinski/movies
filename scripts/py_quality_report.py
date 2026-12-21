#!/usr/bin/env python3
"""THE PYTHON QUALITY REPORT (scripts/py-quality-report; the pre-push `pyquality` check): the Python tools' quality and strict typing,
held by the shared library's gates -- every `.py` and extension-less Python tool under the registry's `python-roots` (scripts/,
.github/scripts/, infra/bin/, infra/nix/bin/, infra/nix/files/, android/scripts/, ios/scripts/), configured by ratchets.tsv:

  ratchets.py_quality   cognitive <= 10, cyclomatic <= 10, inner defs <= 2, function <= 50 lines, file <= 500 lines, clone groups of
                        50+ tokens, no import cycle, held to test/resources/py-quality-baseline.tsv, plus every FAMILY of
                        implementations (the registry's `python-extra-rows`: `--extra-rows` below)
  ratchets.py_types     strict pyright: annotation debt per file (frozen rows, only falling) and every other rule (0), held to
                        test/resources/py-types-baseline.tsv; pyright is the library's pinned one, installed on first use OUTSIDE
                        the checkout; scripts/python-venv's numpy venv is first on its PATH (`pyright-python-env`)
  the migrated tools    scripts/py-quality/migrated.py: their files are held with NO row (`python-strict-files`: `--strict-files`)
  (fan-out, distance, layers, the data guard, the design lint and the names are the design rules': scripts/design-rules/)

  scripts/py-quality-report --check [--range A..B]... [--paths FILE]   both gates' verdicts (exit 1 past a baseline, 2 could not
                                     measure); --paths (the push's changed paths, one a line) type-checks only those files
  scripts/py-quality-report --check-quality [--range A..B]...        the quality gate alone, no pyright (the library's parity run)
  scripts/py-quality-report --update                both baselines rewritten from the measure (falls recorded; a rise is a dated
                                                    row of test/resources/quality-exceptions.tsv)
  scripts/py-quality-report                          the worst rows of each kind as markdown (self-tests are not measured)
  scripts/py-quality-report --families [--out DIR]   every family of the Python tools and their self-tests, ranked (scripts/family-report
                                                    --language py); DIR keeps families.md and families-explain.tsv
  scripts/py-quality-report --extra-rows             the family rows as `kind<TAB>key<TAB>value` (the registry's `python-extra-rows`)
  scripts/py-quality-report --strict-files           the migrated tools' files, one a line (the registry's `python-strict-files`)
  scripts/py-quality-report --tools-dir              where the pinned pyright lives (installed or not)"""
from __future__ import annotations

import argparse
import ast
import os
import sys
from typing import Callable, Dict, List, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(HERE, "py-quality"), os.path.join(HERE, "lib"), os.path.join(HERE, "ratchets_lib")]
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import config, family_python, family_python_run, family_rows, families, imports, js_tools, py_measure, py_quality  # noqa: E402
from ratchets import py_sources, py_types, pyright_run, tool_git, tool_process  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402
import design_rules  # noqa: E402
import migrated  # noqa: E402

ROOT = os.path.dirname(HERE)
FAMILY_EXCEPTIONS = "test/resources/family-exceptions.tsv"
ACTIONS = ("check", "update", "report", "families", "extra-rows", "strict-files", "tools-dir", "check-quality")


def registry_of(root: str, files: Files) -> config.Config:
    return config.load(files, root, tool_process.environment())


def worst(*codes: int) -> int:
    """The highest exit status: 2 could not measure over 1 a violation over 0."""
    return max(codes)


def gate_arguments(args: argparse.Namespace) -> List[str]:
    """The flags both gates take: the checkout and each range."""
    return ["--root", args.root, *(word for rng in args.range for word in ("--range", rng))]


def check(args: argparse.Namespace, files: Files) -> int:
    """The quality gate and the typing gate over the checkout, both run; `--paths` types only the push's own files."""
    paths = ["--paths", args.paths] if args.paths else []
    return worst(py_quality.main(["check", *gate_arguments(args)]), py_types.main(["check", *gate_arguments(args), *paths]))


def check_quality(args: argparse.Namespace, files: Files) -> int:
    """The quality gate alone (no pyright): what the library's parity run judges over each range of main."""
    return py_quality.main(["check", *gate_arguments(args)])


def update(args: argparse.Namespace, files: Files) -> int:
    return worst(py_quality.main(["update", "--root", args.root]), py_types.main(["update", "--root", args.root]))


def report(args: argparse.Namespace, files: Files) -> int:
    return py_quality.main(["report", "--root", args.root])


def sources_of(args: argparse.Namespace, files: Files) -> Dict[str, str]:
    """Every Python file's text, the self-tests' too (the families' and the migrated tools' measures read them)."""
    return py_sources.read_all(tool_git.Git.here(args.root), registry_of(args.root, files))


def healths_of(args: argparse.Namespace, files: Files) -> List[families.Health]:
    """Every family of the Python tools and their self-tests, measured in movies' dialect (a Protocol of scripts/lib is seen by the
    classes importing it)."""
    return family_python_run.measure(sources_of(args, files), family_python.STRUCTURAL, registry_of(args.root, files).setting("python-library"))


def family_limits() -> families.Limits:
    return families.limits_of(design_rules.load(ROOT).limits)


def kept_families(args: argparse.Namespace, files: Files) -> str:
    """The families kept on purpose (test/resources/family-exceptions.tsv), its text."""
    return files.read_text_or(os.path.join(args.root, FAMILY_EXCEPTIONS), "")


def extra_rows(args: argparse.Namespace, files: Files) -> int:
    """The family rows the quality gate holds, a family kept on purpose left to its table."""
    rows = family_rows.held(healths_of(args, files), family_limits(), kept_families(args, files))
    print(family_rows.text_of(rows), end="")
    return 0


def family_report(args: argparse.Namespace, files: Files) -> int:
    """The families ranked on stdout, kept in `--out` (families.md, families-explain.tsv) beside each one past the limit said."""
    said = family_rows.said(healths_of(args, files), family_limits(), "py")
    out = args.out or files.make_scratch("py-quality-")
    files.make_directories(out)
    files.write_text(os.path.join(out, "families.md"), said.report)
    files.write_text(os.path.join(out, "families-explain.tsv"), said.explained)
    sys.stderr.write("".join(f"py-quality-report: {line}\n" for line in said.lines))
    print(said.report, end="")
    return 0


def parsed(sources: Dict[str, str]) -> Dict[str, ast.AST]:
    trees, unparsed = py_measure.parse_all(sources)
    py_measure.refuse_unparsed(unparsed)
    return trees


def strict_files(args: argparse.Namespace, files: Files) -> int:
    """The migrated tools' files (migrated.py): held with no row, whatever the baseline or a trailer says."""
    sources = sources_of(args, files)
    edges = imports.graph(parsed(sources), registry_of(args.root, files).setting("python-library"))
    checkout = migrated.Checkout.of(args.root, files, tool_process.environment())
    print("".join(f"{path}\n" for path in sorted(migrated.files(checkout, sources, edges))), end="")
    return 0


def tools_dir(args: argparse.Namespace, files: Files) -> int:
    """Where the pinned pyright lives (installed or not): the library's toolchain cache, keyed by its lock."""
    toolchain = js_tools.Toolchain(files, tool_process.SubprocessRunner(), tool_process.environment(), pyright_run.SOURCES)
    print(os.path.join(toolchain.cache_root(), "pyright", toolchain.lock_key()))
    return 0


COMMANDS: Dict[str, Callable[[argparse.Namespace, Files], int]] = {
    "check": check, "check-quality": check_quality, "update": update, "report": report, "families": family_report, "extra-rows": extra_rows,
    "strict-files": strict_files, "tools-dir": tools_dir}


def parser() -> argparse.ArgumentParser:
    built = argparse.ArgumentParser(prog="py-quality-report", description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    for action in tuple(a for a in ACTIONS if a != "report"):
        built.add_argument(f"--{action}", dest="action", action="store_const", const=action)
    built.set_defaults(action="report")
    built.add_argument("--range", action="append", default=[])
    built.add_argument("--paths")
    built.add_argument("--out")
    built.add_argument("--root", default=ROOT)
    return built


def main(argv: Sequence[str], files: Files) -> int:
    args = parser().parse_args(argv)
    try:
        return COMMANDS[args.action](args, files)
    except (OSError, RuntimeError, ValueError, tool_git.Failed, family_python_run.CouldNotMeasure) as error:
        print(f"py-quality-report: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
