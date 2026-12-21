#!/usr/bin/env python3
"""The coupling report (CLAUDE.md, Design rules): the production code's coupling, from Zinc's class-dependency record.

THE COUPLING REPORT (CLAUDE.md, Design rules): the production code's coupling, from Zinc's class-dependency record
and, between the classes of one source file, their class files (`sbt couplingReport`, the ratchets library's CouplingReport, coupling.sbt), through
this checkout's kept sbt server (scripts/sbt-warm).

  scripts/coupling-report             the markdown report (module matrix, packages' Ca/Ce/I/A/D, package cycles with
                                      the class references behind every edge, top fan-in/fan-out classes, god hubs,
                                      split packages) to stdout, then the ratchet's verdict against the baseline
  scripts/coupling-report --update    the same, then the measured rows written to test/resources/coupling-baseline.tsv:
                                      every fall recorded; a rise must be committed with `Coupling: <why>`; each
                                      frozen distance row's ceiling kept (`distance-cap`, only falling; over a
                                      conflicted baseline the least of every side's); and
                                      each frozen class's reference set to test/resources/coupling-fanout-refs.tsv
                                      (what a later `Coupling: split of <X>` claim is held to) and every top-level
                                      type's verdict to test/resources/coupling-collaborators.tsv (a type that was a
                                      collaborator and is data needs the `Coupling:` trailer)
  scripts/coupling-report --out DIR   keep rows.tsv, report.md, edges.tsv (every package edge's class references),
                                      fanouts.tsv (every class's held fan-out), collaborators.tsv (every type's
                                      verdict: data, or collaborator and why -- only a collaborator counts) and
                                      shapes.tsv (the evidence behind every data-rule value: `kind key value behind`, the data types a
                                      datafanout row counts among them) in DIR
                                      (default: a temporary directory; a relative DIR is under the checkout)
  scripts/coupling-report --check-split <X> <piece>... [--base REV]
                                      whether the ratchet would accept the WORKING TREE's split of frozen class X
                                      into those pieces under the current rule (each piece below X's row, their
                                      references' union within X's at REV -- default the merge base with
                                      origin/main -- and the distance rows it moves, each with its ceiling and the
                                      headroom left under it), and the `Coupling: split of`
                                      trailer to use: scripts/ci/coupling_ratchet.py split-check, the ratchet's own
                                      code. Exit 0 accepted, 1 refused.
  scripts/coupling-report --simulate <moves.tsv>
                                      what moving classes would do, with no code changed (the library's CouplingSimulate):
                                      the graph with each `<class or pattern><TAB><package>` row's classes moved, each
                                      `<class><TAB>into <class>` row's folded into that class (its fan-out the union of
                                      both), each `layer`/`rank`/`allow` row added to the layer table (a `rank` row
                                      replacing its package's) -- each changed package's types, A, Ca, Ce, I and D,
                                      the baseline rows that change (cycle edges, layer and rank violations, Ce,
                                      distance, fan-out), the package cycles after, every affected class's fan-out
  scripts/coupling-report --exemption-slack
                                      every `class` exemption row's collaborators, read from its class files' methods
                                      (the library's ExemptionSlackReport): each pass-through (only forwarded into a
                                      constructor), builder (used only while built), co-used group (the same methods
                                      use them all), reached-through one (used only beside another that hands it
                                      out), and the suggested cut with the fan-out it leaves; a class within the limit
                                      after it is a stale exemption (coupling-exemptions.yml reports them weekly)

The pre-push hook's `coupling` check runs the same task and scripts/ci/coupling_ratchet.py over the pushed range.
It measures its own checkout: run from inside another one, it refuses (scripts/own-checkout). Exit: the ratchet's
(0 within the baseline, 1 past it; --update 1 when it recorded a rise), 2 a usage error or a failed sbt task."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass, field
from typing import Callable, Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from file_content import has_content  # noqa: E402
from coupling_report_values import asks_task_markdown, markdown_task, ratchet_recorded, sbt_succeeded, split_check_args  # noqa: E402

TOOL = "coupling-report"
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RATCHET = os.path.join(ROOT, "scripts", "ci", "coupling_ratchet.py")
REPORT_FILES = ("rows.tsv", "report.md", "edges.tsv", "fanouts.tsv", "collaborators.tsv", "shapes.tsv")


class Usage(Exception):
    """A command line it does not take: its message said, exit 2."""


@dataclass
class Options:
    update: bool = False
    out: str = ""
    base: str = ""
    simulate: str = ""
    slack: bool = False
    split: str = ""
    pieces: List[str] = field(default_factory=lambda: [])


def value(argv: List[str], i: int) -> str:
    if i + 1 >= len(argv):
        raise Usage(f"{argv[i]} needs a value")
    return argv[i + 1]


def read_split(o: Options, argv: List[str], i: int) -> int:
    """--check-split <X> <piece>...: the index of its last piece."""
    if len(argv) - i < 3:
        raise Usage("--check-split <X> <piece>...")
    o.split = argv[i + 1]
    i += 2
    while i < len(argv) and not argv[i].startswith("--"):
        o.pieces.append(argv[i])
        i += 1
    if not o.pieces:
        raise Usage("--check-split <X> needs at least one piece")
    return i - 1


def read_simulate(o: Options, argv: List[str], i: int, files: Files) -> int:
    if i + 1 >= len(argv) or not files.is_file(argv[i + 1]):
        raise Usage("--simulate <moves.tsv> (an existing file)")
    o.simulate = files.path(argv[i + 1])
    return i + 1


FLAGS = {"--update": "update", "--exemption-slack": "slack"}
VALUES = {"--out": "out", "--base": "base"}


def options(argv: List[str], files: Files) -> Optional[Options]:
    """The options; None when --help asked for the header (printed)."""
    o = Options()
    i = 0
    while i < len(argv):
        word = argv[i]
        if word in ("-h", "--help"):
            print((__doc__ or "").split("\n\n", 1)[1])
            return None
        if word in FLAGS:
            setattr(o, FLAGS[word], True)
        elif word in VALUES:
            setattr(o, VALUES[word], value(argv, i))
            i += 1
        elif word == "--simulate":
            i = read_simulate(o, argv, i, files)
        elif word == "--check-split":
            i = read_split(o, argv, i)
        else:
            raise Usage(f"unknown argument {word}")
        i += 1
    return o


def report_paths(out: str) -> List[str]:
    """The files the coupling report writes under `out`, the first the one that proves the run wrote any."""
    return [os.path.join(out, name) for name in REPORT_FILES]


class CouplingReport:
    def __init__(self, o: Options, env: Dict[str, str], runner: tool_process.Runner, out: str, files: Files) -> None:
        self.files = files
        self.o = o
        self.env = env
        self.runner = runner
        self.out = out

    def ratchet(self, *args: str) -> int:
        sys.stdout.flush()
        return self.runner.run(tool_process.Command(["python3", RATCHET, *args], self.env, cwd=ROOT))

    def sbt(self, task: str, written: str) -> bool:
        """The task in the checkout's kept sbt server, its output in <out>/sbt.log; False (its tail and why said) when
        it failed or left `written` empty."""
        log = os.path.join(self.out, "sbt.log")
        code = self.runner.run(tool_process.Command([os.path.join(ROOT, "scripts", "sbt-warm"), task], self.env,
                                                    log=log, cwd=ROOT))
        if sbt_succeeded(code, has_content(self.files, written)):
            return True
        sys.stderr.write("".join(self.files.read_text(log, errors="replace").splitlines(keepends=True)[-30:]))
        print(f"{TOOL}: sbt {task.split(' ')[0]} failed (log: {log})", file=sys.stderr)
        return False

    def task_markdown(self) -> int:
        """A simulation or the exemption slack: its own task over the same graph, its markdown to stdout."""
        md, task = markdown_task(self.o.simulate, self.out)
        if not self.sbt(task, md):
            return 2
        sys.stdout.write(self.files.read_text(md, errors="replace"))
        return 0

    def report(self) -> int:
        files = report_paths(self.out)
        if not self.sbt("couplingReport " + " ".join(files), files[0]):
            return 2
        return self.checker()(files)

    def checker(self) -> Callable[[List[str]], int]:
        """The check this run makes of the report: the split one under --check-split, else the ratchet's."""
        return self.check_split if self.o.split else self.check

    def check_split(self, files: List[str]) -> int:
        return self.ratchet(*split_check_args(files[0], files[3], self.o.split, self.o.pieces, self.o.base))

    def check(self, files: List[str]) -> int:
        rows, report, edges, fanouts, collaborators = files[0], files[1], files[2], files[3], files[4]
        sys.stdout.write(self.files.read_text(report, errors="replace") + "\n")
        code = self.ratchet("check", "--current", rows, "--edges", edges, "--fanouts", fanouts, "--collaborators", collaborators)
        return self.update(rows, fanouts, collaborators) if self.o.update else code

    def write_fanout_refs(self, rows: str, fanouts: str) -> int:
        """The references behind every frozen fan-out row, written beside the baseline; the ratchet's exit."""
        refs = self.runner.capture(tool_process.Command(
            ["python3", RATCHET, "refs", "--current", rows, "--fanouts", fanouts], self.env, cwd=ROOT))
        sys.stderr.write(refs.stderr)
        self.files.write_text(os.path.join(ROOT, "test", "resources", "coupling-fanout-refs.tsv"), refs.stdout)
        return refs.code

    def update(self, rows: str, fanouts: str, collaborators: str) -> int:
        code = self.ratchet("update", "--current", rows, "--baseline", "test/resources/coupling-baseline.tsv",
                            "--fanouts", fanouts, "--collaborators", collaborators)
        if not ratchet_recorded(code):
            return code
        refs_code = self.write_fanout_refs(rows, fanouts)
        if refs_code != 0:
            return refs_code
        print(f"{TOOL}: wrote test/resources/coupling-baseline.tsv, coupling-fanout-refs.tsv and coupling-collaborators.tsv -- a rise is committed "
              "with a `Coupling: <why>` trailer")
        return code

    def main(self) -> int:
        self.files.make_directories(self.out)
        if asks_task_markdown(self.o.simulate, self.o.slack):
            return self.task_markdown()
        return self.report()


def main(argv: List[str], files: Files) -> int:
    runner = tool_process.SubprocessRunner()
    env = dict(machine.environment())
    own = runner.run(tool_process.Command([os.path.join(ROOT, "scripts", "own-checkout"),
                                           os.path.join(ROOT, "scripts", TOOL)], env))
    if own != 0:
        return 2
    try:
        o = options(argv, files)
    except Usage as e:
        print(f"{TOOL}: {e}", file=sys.stderr)
        return 2
    if o is None:
        return 0
    if o.out:
        return CouplingReport(o, env, runner, os.path.join(ROOT, o.out), files).main()
    with files.scratch(f"{TOOL}.") as out:
        return CouplingReport(o, env, runner, out, files).main()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
