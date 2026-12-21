#!/usr/bin/env python3
"""The JS/TS quality report: complexity, length, clones and coupling of the production JS/TS
THE JS/TS QUALITY REPORT: the Scala code-quality and coupling measures (CLAUDE.md, "Code quality ratchets" and
"Coupling is reviewed") taken over the JavaScript and TypeScript, per area (scripts/js-quality/areas.tsv). Every area
is REPORTED; the production ones (scripts/js-quality/ratchet-areas.tsv: web/src/main/assets/js and
infra/version-dashboard/src) are also GATED, by the shared library's JS/TS gate (ratchets.js_quality, configured by ratchets.tsv's
`quality-language js` row; the pre-push `jsquality` check) against test/resources/js-quality-baseline.tsv:

  scripts/js-quality-report --check [--range A..B]...   the production rows held to the baseline (exit 1 past it)
  scripts/js-quality-report --update                     the baseline rewritten from them (falls recorded; a rise is
                                                         committed with its kind's trailer)
  scripts/js-quality-report --families [--out DIR]       the production areas' families ranked (scripts/family-report
                                                         --language js); DIR keeps families-explain.tsv
  scripts/js-quality-report --extra-rows                 the rows the library's gate cannot measure -- every family of
                                                         implementations and its smells, the Twirl templates' inline
                                                         scripts -- as `kind<TAB>key<TAB>value` (the registry's `extra-rows`)

  scripts/js-quality-report                      the markdown report to stdout
  scripts/js-quality-report --out DIR            also keep report.md, functions.tsv, coupling.tsv and over-limit.tsv
                                                 (`kind<TAB>key<TAB>value`, every item over a limit) in DIR
  scripts/js-quality-report --root DIR [--area NAME[:globals]=PATH[,PATH...]]...
                                                 another checkout (e.g. ~/projects/events --area app=packages);
                                                 --areas FILE reads the areas from a file of areas.tsv's shape

  scripts/js-quality-report --tools-dir         where the pinned tools live (installed or not), and nothing else

The measures are the library's node package (vendor/ratchets/node/js-quality: report.js, facts.js, coupling.js, clones.js,
functions.js) and its pinned tools, installed by `npm ci` on first run OUTSIDE the checkout (ratchets.js_tools: $RATCHETS_TOOL_CACHE,
default ~/.cache/ratchets/js-quality/<lock hash>/node_modules), shared by every worktree: a node_modules left in the tree was read
by the next test's `grep -r`, Order independence #99:
  cognitive complexity  <= 10   eslint-plugin-sonarjs `cognitive-complexity` (Sonar's own implementation)
  cyclomatic complexity <= 10   ESLint core `complexity`
  inner defs            <= 2    named functions (declarations, `const f = () =>`) a function holds; not callbacks
  function length       <= 50   ESLint core `max-lines-per-function` (physical lines; IIFEs not counted)
  file length           <= 500  physical lines
  clone groups (50+ tokens)     jscpd, import/require lines skipped, pairs joined into groups
  fan-out <= 9, cycles, D <= 0.20 (directories of 8+ modules)
                                dependency-cruiser's resolved imports; for classic browser scripts (kind `globals`)
                                the `/* global */` lines resolved to the file whose `/* exported */` offers the name
Each JS function is measured by itself, a callback as a function of its own (Scala folds lambdas into their
method). The ratchet also holds every FAMILY of implementations -- an interface or abstract class and every class or
interface-typed object literal reaching it, the tests' too (the library's family_js_run: ratchets.family_facts.js, ratchets.families)
-- past the design rules' `family-score`: a rise refused outright (families.md, families-explain.tsv beside over-limit.tsv).
A module stands for a class and its directory for a package; fan-out counts every module used.
"""
from __future__ import annotations

import argparse
import json
import os
import signal
import sys
from dataclasses import dataclass, field
from typing import List, Mapping, NoReturn

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(HERE, "lib"), os.path.join(HERE, "ratchets_lib")]
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import js_quality  # noqa: E402
from ratchets.js_tools import Toolchain  # noqa: E402
from web_templates import twirl_scripts  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402
from ratchets import families, family_js_run, family_rows  # noqa: E402
from ratchets.seams.tool_files import Files as LibraryFiles, LocalDisk  # noqa: E402
import design_rules  # noqa: E402

TOOLS = os.path.join(HERE, "js-quality")  # areas.tsv, ratchet-areas.tsv (the measures are the library's)
TEST_ROOTS = ("infra/version-dashboard/test", "web/src/page", "page-tests-playwright")  # read for drift: a fake copying a member
AREAS = os.path.join(TOOLS, "ratchet-areas.tsv")
TABLE = design_rules.load(os.path.dirname(HERE))  # the design rules: the method and family limits
GATE_COMMANDS = ("check", "update")


class Refused(Exception):
    """What stops the report, said on stderr: the exit status and its line."""

    def __init__(self, status: int, line: str = "") -> None:
        super().__init__(line)
        self.status = status
        self.line = line


@dataclass
class Options:
    files: Files
    runner: tool_process.Runner
    toolchain: Toolchain
    root: str = os.path.dirname(HERE)
    out: str = ""
    args: List[str] = field(default_factory=lambda: [])
    ratchet: str = ""
    ranges: List[str] = field(default_factory=lambda: [])
    print_tools: bool = False


def value(argv: List[str], i: int) -> str:
    if i + 1 >= len(argv):
        raise Refused(2, f"js-quality-report: {argv[i]} needs a value")
    return argv[i + 1]


def directory(files: Files, path: str) -> str:
    if not files.is_dir(path):
        raise Refused(1, f"js-quality-report: no directory {path}")
    return os.path.abspath(path)


def read_word(o: Options, argv: List[str], i: int) -> int:
    """`argv[i]` (and its value) read into `o`: the index of the last word taken."""
    word = argv[i]
    if word == "--root":
        o.root = directory(o.files, value(argv, i))
    elif word == "--out":
        o.out = value(argv, i)
    elif word in ("--area", "--areas"):
        o.args += [word, value(argv, i)]
    elif word == "--range":
        o.ranges += ["--range", value(argv, i)]
    elif word in ("--check", "--update", "--families", "--extra-rows"):
        o.ratchet = word[2:]  # `families` / `extra-rows`: the production areas measured and said, no ratchet
        return i
    elif word == "--tools-dir":
        o.print_tools = True
        return i
    else:
        raise Refused(2, f"js-quality-report: unknown argument {word}")
    return i + 1


def limits_file(o: Options, where: str) -> str:
    """The design rules' limits as the library's report.js reads them, written into `where`."""
    path = os.path.join(where, "limits.json")
    o.files.write_text(path, js_quality.limits_json(TABLE))
    return path


def node_status(o: Options, node: List[str], env: Mapping[str, str]) -> int:
    """A node run's exit status: its stdout dropped, its stderr this process's."""
    return o.runner.capture(tool_process.Command(node, env, stderr_through=True)).code


def run_report(o: Options, installed: str, root: str, where: str, arguments: List[str]) -> int:
    """The library's report.js over `root` into `where` under the design rules' limits; its exit status."""
    return o.toolchain.run_node(installed, ["--root", root, "--out", where, "--limits", limits_file(o, where), *arguments], root)


def module_paths(modules_json: str) -> List[str]:
    """The files a measured pass read (the JS/TS report's modules.json)."""
    modules: List[Mapping[str, str]] = json.loads(modules_json)
    return [str(m["path"]) for m in modules]


class GitListing:
    """`git -C root <args>` lines, the library's Tracked: a scratch checkout (the Twirl templates' inline scripts) lists nothing."""

    def __init__(self, runner: tool_process.Runner, root: str, env: Mapping[str, str]) -> None:
        self.runner, self.root, self.env = runner, root, env

    def lines(self, *args: str) -> List[str]:
        done = self.runner.capture(tool_process.Command(["git", "-C", self.root, *args], self.env))
        return done.stdout.splitlines() if done.code == 0 else []


def family_pass(o: Options, root: str, where: str, env: Mapping[str, str], kept: str) -> List[families.Health]:
    """A measured pass's families (the library's family_js_run over this pass's files, modules.json, and the pass's functions.tsv),
    their rows appended to its extra.tsv (a family kept on purpose, in `kept`, left to its table). The Twirl pass's scratch checkout
    may hold few sources: no floor."""
    production = os.path.join(where, "production-files.txt")
    o.files.write_text(production, "".join(f"{path}\n" for path in module_paths(o.files.read_text(os.path.join(where, "modules.json")))))
    functions = os.path.join(where, "functions.tsv")
    arguments = argparse.Namespace(dialect="estree", areas=None, production_files=production, test_root=list(TEST_ROOTS),
                                   functions_tsv=functions if o.files.is_file(functions) else None, clones=None, floor=0)
    library_files = LibraryFiles(LocalDisk(), root)
    try:
        healths = family_js_run.measure(family_js_run.Node(o.toolchain, library_files, root), arguments, library_files,
                                      GitListing(o.runner, root, env), where)
    except family_js_run.CouldNotMeasure as e:
        raise Refused(2, f"js-quality-report: {e}") from None
    extra = os.path.join(where, "extra.tsv")
    rows = family_rows.held(healths, families.limits_of(TABLE.limits), kept)
    o.files.write_text(extra, o.files.read_text_or(extra, "") + family_rows.text_of(rows))
    return healths


def said_families(o: Options, out: str, found: List[families.Health]) -> None:
    """Every pass's families written into `out` (families.md, families-explain.tsv), each past the limit said."""
    said = family_rows.said(found, families.limits_of(TABLE.limits), "js")
    o.files.write_text(os.path.join(out, "families.md"), said.report)
    o.files.write_text(os.path.join(out, "families-explain.tsv"), said.explained)
    sys.stderr.write("".join(f"js-quality-report: {line}\n" for line in said.lines))


def measure_production(o: Options, installed: str, out: str) -> int:
    """The production areas measured (their families, and the over-limit rows the library's report wrote, into `out`), then the
    Twirl templates' inline `<script>`s (web_templates/twirl_scripts.py: the production JS they are, as virtual files of a scratch
    checkout), their rows into `out`'s extra.tsv beside the families' (what the library's gate cannot measure); the first pass's
    node status, else the second's. Every pass's families are said (said_families)."""
    env = o.toolchain.node_env(installed)
    kept = o.files.read_text_or(os.path.join(o.root, design_rules.FAMILY_EXCEPTIONS), "")
    found: List[families.Health] = []

    def measure(root: str, where: str) -> int:
        status = run_report(o, installed, root, where, ["--areas", AREAS])
        found.extend(family_pass(o, root, where, env, kept) if status == 0 else [])
        return status

    status = measure(o.root, out) or twirl_scripts.measure(o.files, o.root, measure, os.path.join(os.path.abspath(out), "extra.tsv"))
    said_families(o, out, found)
    return status


def print_extra_rows(o: Options, out: str) -> int:
    """`--extra-rows`: the rows of extra.tsv (never a limit: the library's gate holds those)."""
    for line in o.files.read_text_or(os.path.join(out, "extra.tsv"), "").splitlines():
        if line and not line.startswith("limit\t"):
            print(line)
    return 0


def print_families(o: Options, out: str) -> int:
    """`--families`: the production areas' families, ranked."""
    print(o.files.read_text(os.path.join(out, "families.md")), end="")
    return 0


def print_report(o: Options, out: str) -> int:
    """The plain report: report.md, as report.js printed it."""
    print(o.files.read_text(os.path.join(out, "report.md")), end="")
    return 0


AFTER_MEASURE = {"": print_report, "extra-rows": print_extra_rows, "families": print_families}


def gate(o: Options) -> int:
    """`--check` / `--update`: the library's JS/TS gate over `o.root` (it measures, then adds `--extra-rows`' rows)."""
    return js_quality.main([o.ratchet, "--root", o.root, *o.ranges])


def measure(o: Options, installed: str, out: str) -> int:
    """The report over the given areas, or the production areas with their families and inline scripts for a ratchet mode."""
    return measure_production(o, installed, out) if o.ratchet else run_report(o, installed, o.root, out, o.args)


def report(o: Options, installed: str, out: str) -> int:
    return measure(o, installed, out) or AFTER_MEASURE[o.ratchet](o, out)


def ended(signum: int, _frame: object) -> NoReturn:
    sys.exit(128 + signum)  # through the finally that removes a scratch --out


def read_options(o: Options, argv: List[str]) -> bool:
    """`argv` read into `o`; whether --help came first (each word is read in turn, as the shell tool did)."""
    i = 0
    while i < len(argv):
        if argv[i] in ("-h", "--help"):
            return True
        i = read_word(o, argv, i) + 1
    return False


def installed_tools(toolchain: Toolchain) -> str:
    """The pinned tools' directory, installed when absent; Refused (exit 2) when node, npm or the install is missing."""
    try:
        return toolchain.ensure()
    except RuntimeError as e:
        raise Refused(2, f"js-quality-report: {e}") from None


def run(argv: List[str], files: Files, runner: tool_process.Runner, toolchain: Toolchain) -> int:
    o = Options(files, runner, toolchain)
    if read_options(o, argv):
        print("Purpose: " + (__doc__ or ""), end="")
        return 0
    if o.print_tools:
        print(toolchain.installed_dir())
        return 0
    if o.ratchet in GATE_COMMANDS:
        return gate(o)
    installed = installed_tools(toolchain)
    if o.out:
        return report(o, installed, o.out)
    signal.signal(signal.SIGTERM, ended)
    with files.scratch() as out:
        return report(o, installed, out)


def main() -> int:
    try:
        return run(sys.argv[1:], Files.here(), tool_process.SubprocessRunner(), Toolchain.here())
    except Refused as e:
        if e.line:
            print(e.line, file=sys.stderr)
        return e.status


if __name__ == "__main__":
    sys.exit(main())
