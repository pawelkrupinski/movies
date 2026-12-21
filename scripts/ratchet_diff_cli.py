#!/usr/bin/env python3
"""The ratchet diff (CLAUDE.md, the coupling and code-quality ratchets): every frozen row that changed between two refs
THE RATCHET DIFF (CLAUDE.md, the coupling and code-quality ratchets): every frozen row that changed between two refs --
complexity (cognitive, cyclomatic, inner-defs), length (method, file), duplication, fan-out, package D, cycles, and the
JS/TS ratchet's rows (`js <kind>`, test/resources/js-quality-baseline.tsv), the Swift and Kotlin ratchets' (`swift <kind>`,
`kotlin <kind>`), the Nix, Terraform and Twirl-markup ratchets' (`nix <kind>`...) and the shell migration gate's (`shell-*`, test/resources/shell-baseline.tsv) -- as a
before -> after table marked fell / rose / new / measured / removed / moved, then per metric the totals and how many rows are
still over the limit. A lane's report pastes this, never numbers written by hand.

  scripts/ratchet-diff <base>..<head>          markdown, read from the committed baselines at each ref (cheap)
  scripts/ratchet-diff <base>                  the same, <head> HEAD
  scripts/ratchet-diff --tsv <base>..<head>    the same rows as TSV
  scripts/ratchet-diff --measure <base>        the head side measured from this WORKING TREE (scripts/quality-report
                                               and scripts/coupling-report --out, through sbt-warm, and
                                               scripts/js-quality-report's production areas, and
                                               scripts/mobile-quality-report per language) instead of its
                                               committed baselines: a fall nobody recorded with --update shows too
                                               (run this checkout's own copy: another's measures its tree)

The table and its marks: scripts/ci/ratchet_diff.py.
"""
from __future__ import annotations

import os
import signal
import sys
from dataclasses import dataclass
from typing import List, Mapping, NoReturn, Optional

# ratchet_diff_cli_test.py runs a copy of it in a scratch checkout, beside own-checkout and the Files seam it imports
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, "scripts", "lib"))
import tool_process  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from file_content import has_content  # noqa: E402
# each measure: its name (its --out directory's and the table's --<name>-rows flag), its tool, the rows file it must
# leave there, and the arguments it takes before --out
MEASURES = (("quality", "quality-report", "rows.tsv", ()), ("coupling", "coupling-report", "rows.tsv", ()),
            ("js", "js-quality-report", "over-limit.tsv", ("--areas", os.path.join(ROOT, "scripts", "js-quality", "ratchet-areas.tsv"))),
            ("swift", "mobile-quality-report", "swift-over-limit.tsv", ("--language", "swift")),
            ("kotlin", "mobile-quality-report", "kotlin-over-limit.tsv", ("--language", "kotlin")),
            ("nix", "config-quality-report", "nix-over-limit.tsv", ("--language", "nix")),
            ("terraform", "config-quality-report", "terraform-over-limit.tsv", ("--language", "terraform")),
            ("twirl", "config-quality-report", "twirl-over-limit.tsv", ("--language", "twirl")),
            ("sync", "nosync-report", "sync-over-limit.tsv", ()))


class Refused(Exception):
    """Exit 2, with its line on stderr (none: the line was already said)."""


@dataclass
class Options:
    measure: bool = False
    tsv: bool = False
    range: str = ""


def read(argv: List[str]) -> Optional[Options]:
    """The options, None when --help came first (each word is read in turn, as the shell tool did)."""
    o = Options()
    for word in argv:
        if word in ("-h", "--help"):
            return None
        if word == "--measure":
            o.measure = True
        elif word == "--tsv":
            o.tsv = True
        elif word.startswith("-"):
            raise Refused(f"ratchet-diff: unknown argument {word}")
        elif o.range:
            raise Refused("ratchet-diff: one range")
        else:
            o.range = word
    if not o.range:
        raise Refused("ratchet-diff: <base>..<head> (or <base>) is required")
    return o


def rev(ref: str, runner: tool_process.Runner, env: Mapping[str, str]) -> str:
    return runner.capture(tool_process.Command(["git", "rev-parse", ref], env, stderr_through=True)).stdout.strip()


def require_own_checkout(runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    """Refused (scripts/own-checkout says why) when this script is not the current checkout's own copy."""
    if runner.run(tool_process.Command([os.path.join(ROOT, "scripts", "own-checkout"), os.path.abspath(__file__)], env)) != 0:
        raise Refused()


def require_working_tree(head: str, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    """Refused unless `head` is the commit the working tree is at: --measure measures the working tree."""
    if rev(head, runner, env) != rev("HEAD", runner, env):
        raise Refused("ratchet-diff: --measure measures this working tree: give <base> or <base>..HEAD")


def guard_checkout(head: str, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    """The measure reads this script's checkout, the refs come from the current one: they must be the same checkout (a
    worktree calling the root checkout's copy measured main's tree and said "No ratchet row changed")."""
    require_own_checkout(runner, env)
    if head:
        require_working_tree(head, runner, env)


def run_measures(work: str, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    """Each measure over this tree, its output in <work>/<name> and its log in <work>/<name>.log."""
    for name, tool, _, before_out in MEASURES:
        command = [os.path.join(ROOT, "scripts", tool), *before_out, "--out", os.path.join(work, name)]
        runner.run(tool_process.Command(command, env, log=os.path.join(work, name + ".log")))


def require_rows(files: Files, work: str, name: str, path: str) -> None:
    """Refused, its log's tail said first, when the `name` measure wrote no rows at `path`."""
    if not has_content(files, path):
        sys.stderr.write("".join(list(files.lines(os.path.join(work, name + ".log")))[-20:]))
        raise Refused(f"ratchet-diff: the {name} measure wrote no rows")


def measured_rows(files: Files, work: str, runner: tool_process.Runner, env: Mapping[str, str]) -> List[str]:
    """Each measure run over this tree, its output in a log; the table's row flags, or Refused naming one that wrote
    none (its log's tail first)."""
    run_measures(work, runner, env)
    return row_flags(files, work)


def row_flags(files: Files, work: str) -> List[str]:
    """`--<name>-rows <file>` for each measure, once every one wrote its rows."""
    rows: List[str] = []
    for name, _, rows_file, _ in MEASURES:
        path = os.path.join(work, name, rows_file)
        require_rows(files, work, name, path)
        rows += [f"--{name}-rows", path]
    return rows


def table(args: List[str], o: Options, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    command = [sys.executable, os.path.join(ROOT, "scripts", "ci", "ratchet_diff.py"), *args]
    return runner.run(tool_process.Command(command + (["--tsv"] if o.tsv else []), env))


def ended(signum: int, _frame: object) -> NoReturn:
    sys.exit(128 + signum)  # through the finally that removes the measures' directory


def run(argv: List[str], files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    o = read(argv)
    if o is None:
        print(PURPOSE, end="")
        return 0
    return diff(o, files, runner, env)


PURPOSE = "Purpose: " + (__doc__ or "")


def head_flags(dots: str, head: str) -> List[str]:
    """`--head <head>` for a `base..head` range; none for a bare base (the working tree)."""
    return ["--head", head] if dots and head else []


def diff(o: Options, files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    """The table of the range's rows: the head's, or (--measure) this working tree's own measured now."""
    base, dots, head = o.range.partition("..")
    args = ["--base", base]
    if not o.measure:
        return table(args + head_flags(dots, head), o, runner, env)
    guard_checkout(head, runner, env)
    signal.signal(signal.SIGTERM, ended)
    with files.scratch("ratchet-diff-") as work:
        return table(args + measured_rows(files, work, runner, env), o, runner, env)


def main() -> int:
    try:
        return run(sys.argv[1:], Files.here(), tool_process.SubprocessRunner(), machine.environment())
    except Refused as e:
        if str(e):
            print(e, file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
