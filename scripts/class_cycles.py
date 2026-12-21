#!/usr/bin/env python3
"""The class cycles of one package (CLAUDE.md, Design rules; the library's ClassCyclesReport, `sbt couplingClassCycles`)

THE CLASS CYCLES OF ONE PACKAGE: which of a package's classes cannot be pulled apart before it is split -- from the
coupling report's own graph (Zinc's record and the class files), through this checkout's kept sbt server
(scripts/sbt-warm).

  scripts/class-cycles <package>                  the strongly connected components of 2+ classes among the classes of
                                                  the package and its sub-packages, largest first
  scripts/class-cycles <package> --order a<b<c    and, for that order of groups bottom up (each a comma-separated list of
                                                  class names, full or relative to the package, `*` any run of
                                                  characters: `Listing,Evidence<*Measures<*`), every class edge
                                                  pointing up it, by group pair
  scripts/class-cycles <package> --order FILE     the order as a `<class><TAB><group>` table (groups bottom up by their
                                                  number when all are numbers, else by their first row)
  --out FILE                                      also keep the markdown in FILE

Quote an inline order: `<` is the shell's redirection. Exit 0 with the report on stdout, 2 on a usage or sbt error."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass
from typing import List, Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_process  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from file_content import has_content  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
USAGE = "usage: scripts/class-cycles <package> [--order 'a<b<c' | --order FILE] [--out FILE]"
LOG_TAIL = 30
HELP = (__doc__ or "").split("\n", 1)[1].strip("\n")


class Usage(Exception):
    """A command line it does not take: its message said (with the usage line), exit 2."""


@dataclass
class Options:
    package: str = ""
    order: str = ""
    out: str = ""


def flag_value(argv: List[str], i: int) -> str:
    if i + 1 >= len(argv):
        raise Usage(USAGE)
    return argv[i + 1]


def read_word(o: Options, argv: List[str], i: int) -> int:
    """`o` with the word at argv[i] read into it; the index of the last word it took."""
    word = argv[i]
    if word == "--order":
        o.order = flag_value(argv, i)
        return i + 1
    if word == "--out":
        value = flag_value(argv, i)
        o.out = value if os.path.isabs(value) else os.path.join(os.getcwd(), value)
        return i + 1
    if word.startswith("-"):
        raise Usage(f"class-cycles: unknown argument {word}\n{USAGE}")
    if o.package:
        raise Usage(USAGE)
    o.package = word
    return i


def read_options(argv: List[str], files: Files) -> Optional[Options]:
    """The options, None when --help asked for the header (printed)."""
    if any(word in ("-h", "--help") for word in argv):
        print(HELP)
        return None
    o = Options()
    i = 0
    while i < len(argv):
        i = read_word(o, argv, i) + 1
    if not o.package:
        raise Usage(USAGE)
    if " " in o.order:
        raise Usage("class-cycles: an order has no spaces (groups split by <, classes by ,)")
    if o.order and files.is_file(o.order):
        o.order = os.path.abspath(o.order)  # the sbt server runs in the checkout's root
    return o


def sbt_failure(files: Files, log: str, why: str) -> int:
    """Say the tail of sbt's log at `log` and `why`; the usage-class exit 2."""
    print("\n".join(files.read_text(log).splitlines()[-LOG_TAIL:]), file=sys.stderr)
    print(f"class-cycles: {why}", file=sys.stderr)
    return 2


def sbt_failure_reason(status: int, wrote_report: bool) -> str:
    """Why the sbt task gave no report (its exit status first, then an empty file); "" when it gave one."""
    if status != 0:
        return "sbt couplingClassCycles failed"
    return "" if wrote_report else "sbt couplingClassCycles wrote no report"


def cycles_task(o: Options, cycles: str) -> str:
    """The sbt task: the package's class cycles into `cycles`, in the proposed order when one is given."""
    return f"couplingClassCycles {o.package} {cycles}" + (f" {o.order}" if o.order else "")


def report(o: Options, files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    with files.scratch("class-cycles-") as tmp:
        return report_in(tmp, o, files, runner, env)


def report_in(tmp: str, o: Options, files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    """The sbt task run, its report printed (and copied to --out); sbt's log in `tmp` says why it failed."""
    cycles = os.path.join(tmp, "cycles.md")
    task = cycles_task(o, cycles)
    log = os.path.join(tmp, "sbt.log")  # stdout and stderr in the order they came
    status = runner.run(tool_process.Command([os.path.join(ROOT, "scripts", "sbt-warm"), task], env, log=log, cwd=ROOT))
    wrote = has_content(files, cycles)
    failure = sbt_failure_reason(status, wrote)
    if failure:
        return sbt_failure(files, log, failure)
    if o.out:
        files.copy_file(cycles, o.out)  # it measures its own checkout: the copy is made while the file exists
    sys.stdout.write(files.read_text(cycles))
    return 0


def main(argv: List[str], files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    own = runner.run(tool_process.Command([os.path.join(ROOT, "scripts", "own-checkout"),
                                           os.path.join(ROOT, "scripts", "class-cycles")], env))
    if own != 0:
        return 2  # it measures its own checkout: never another one's
    try:
        o = read_options(argv, files)
    except Usage as e:
        print(e, file=sys.stderr)
        return 2
    return 0 if o is None else report(o, files, runner, env)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here(), tool_process.SubprocessRunner(), machine.environment()))
