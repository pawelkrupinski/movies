#!/usr/bin/env python3
# Purpose: Mutation testing of only the production Scala files a range of main changed (Stryker4s on CI after landing; a report, never a gate)
"""Mutation testing of only the production Scala files a range of main changed (Stryker4s on CI after landing; a report)
THE CHEAP PASS (the owner, 2026-12-28, "Mutation testing: cheap passes first, the full run decides"): after a landing,
Stryker4s mutates only the production Scala sources the landed range changed, on CI, one module after another in ONE
job (.github/workflows/mutation-changed.yml), and reports each changed file's surviving mutants. It never gates: the
weekly whole-module run (code-reports.yml, scripts/mutation-report) and its surviving-mutants gate stay the gate and the
cross-check. The settings are the weekly run's (code_reports.mutation_commands: the base directory the repository root,
the same excluded specs, the integration suites of common, identity, web and worker), over the selected files only.

  scripts/mutation-changed plan --head SHA [--base SHA] [--fallback SHA] [--max-files N]
      the workflow's plan: which range, which files. The base is --base when given (a dispatch's), else the head of the
      newest SUCCESSFUL run of the workflow on main that is an ancestor of SHA (every commit since it is covered, so
      pushes queued behind a run collapse into one run over all of them), else --fallback (a push's `before`). Prints
      GITHUB_OUTPUT lines: `run=true|false`, `range=<base>..<head>`, `selection=<json>` ({module: [mutate entries: a path, or `path:first-last` a changed line range]}, at most
      --max-files files, default 12; the rest are left to the weekly run and named in `why`), `integration=true|false`
      (a selected module mutates under its integration suites too: the job starts Mongo), `why=<one line>`,
      `previous=<json>` ({module: {name, run}}: with --repository O/R and --run ID, the weekly run's lookup
      (code_reports.previous_runs) of the newest other run keeping the `mutation-report-<name>` artifact of each selected
      module -- a sharded module's name that of the shard holding most of the selected files; {} for none),
      `coverage=<json>` ({module: {rows: [{name, run}], tests: [suite]}}: every weekly row -- each shard -- holding a
      selected file whose report some other run keeps, and the suites the range's changed test sources of the module declare).
  scripts/mutation-changed run --selection JSON [--previous JSON --repository O/R] [--coverage JSON] [--compile fresh|kept]
                               [--concurrency N] [--sbt PROGRAM] [--cores N] [--log FILE] [--out DIR]
      Stryker over each module's selected files, a module at a time; then the survivors (Survived and NoCoverage) per
      file: GitHub `::warning` annotations (one a surviving file) and a Markdown summary on stdout, and `survivors.tsv`
      (path, line, status, mutator, replacement) in --out (default target/mutation-changed). --previous: each module's
      earlier report is downloaded (`gh run download`) and handed to the fork as the weekly run's is (killer-first order);
      one that cannot be downloaded only loses the order. Exit 1 when sbt failed or
      wrote no report for a module: survivors alone never fail it.
      --coverage (the plan's): THE NARROWED SPECS (`narrowed`): each row's report downloaded, a module runs only the suites
      that covered a mutant of every one of its selected files, plus its changed suites; a selected file no report holds,
      or none covered, runs every spec. --compile kept: the mutated compile in a place of its own (mutation_tuning.CompileMode),
      incremental when the workflow restored an earlier run's. Both off by default: the workflow's dispatch inputs turn
      them on, each judged against a run without it (docs/design/mutation-speedup.md).

THE SELECTION is pure (`selected`): a changed, added or renamed `<module>/src/main/scala/**.scala` of a module the weekly
run mutates (code_reports.PRODUCTION_MODULES: geodata, the kits and the test trees never). A `Target` is the changed
LINE RANGES of its file (the stryker4s fork's `path:10-20` entries, 1.1.2-bitcashier.10: only the mutants overlapping a
range are made): the lines the range added or modified, hunks merged by the diff (`changed_ranges`); a file new in the
range is mutated whole, and one whose range only deleted lines is left out (nothing of it to mutate).
"""
from __future__ import annotations

import argparse
import difflib
import json
import os
import re
import sys
from collections import Counter
from typing import Any, Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import code_reports  # noqa: E402
import mutation_tuning  # noqa: E402
from mutation_check import newest_report  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_git import Git, GitRepo, SubprocessGitRepo  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402
from vcs import tool_github  # noqa: E402

WORKFLOW = "mutation-changed.yml"
# The files one run mutates at most (probe: this workflow's dispatch over a recent identity range, base: not yet measured).
MAX_FILES = 12
SURVIVING = ("Survived", "NoCoverage")
OUT = os.path.join("target", "mutation-changed")
PREVIOUS_DIRECTORY = os.path.join("target", "previous-mutation-report", "{}")
Runs = Callable[[], Optional[List[Dict[str, Any]]]]


Range = Tuple[int, int]  # first and last line (from 1) of a run of added or modified lines


class Target(NamedTuple):
    """One source to mutate: its module, its repository-relative path and the line ranges to mutate (none: the whole file)."""
    module: str
    path: str
    ranges: Tuple[Range, ...] = ()

    def entries(self) -> List[str]:
        """The fork's `mutate` entries: the path alone for the whole file, else `path:first-last` a range."""
        return [f"{self.path}:{first}-{last}" for first, last in self.ranges] or [self.path]


class Survivor(NamedTuple):
    path: str
    line: int
    status: str
    mutator: str
    replacement: str


# ── the selection (pure) ─────────────────────────────────────────────────────────────────────────────────────────
def target_of(path: str, ranges: Mapping[str, Tuple[Range, ...]]) -> Optional[Target]:
    """The Target a changed path is (its line ranges from `ranges`, none: whole), None when the weekly run never mutates it."""
    module, _, rest = path.partition("/")
    if module in code_reports.PRODUCTION_MODULES and rest.startswith("src/main/scala/") and path.endswith(".scala"):
        return Target(module, path, ranges.get(path, ()))
    return None


def selected(changed: Sequence[str], most: int, ranges: Mapping[str, Tuple[Range, ...]] = {}
             ) -> Tuple[List[Target], List[Target]]:
    """(the Targets to mutate, those past `most` left to the weekly run): the weekly run's module order, then path."""
    targets = sorted({t for t in (target_of(p, ranges) for p in changed) if t is not None},
                     key=lambda t: (code_reports.PRODUCTION_MODULES.index(t.module), t.path))
    return targets[:most], targets[most:]


def changed_ranges(before: Optional[str], after: str) -> Tuple[Range, ...]:
    """The runs of `after`'s lines (from 1) that are added or modified against `before`; empty when it only deleted lines
    or changed none; `before` None (a new file): empty too, the whole file. A diff's hunks, as `git diff -U0` gives them."""
    if before is None:
        return ()
    ops = difflib.SequenceMatcher(None, before.splitlines(), after.splitlines(), autojunk=False).get_opcodes()
    return tuple((j1 + 1, j2) for tag, _, _, j1, j2 in ops if tag in ("insert", "replace"))


def by_module(targets: Sequence[Target]) -> Dict[str, List[str]]:
    grouped: Dict[str, List[str]] = {}
    for target in targets:
        grouped.setdefault(target.module, []).extend(target.entries())
    return grouped


def newest_covered(runs: Optional[Sequence[Mapping[str, Any]]], is_ancestor: Callable[[str], bool]) -> Optional[str]:
    """The head of the newest successful run (`runs` newest first) that is an ancestor of the head; None when none is."""
    heads = [str(r.get("headSha") or "") for r in runs or () if r.get("conclusion") == "success"]
    return next((h for h in heads if h and is_ancestor(h)), None)


def why_line(chosen: Sequence[Target], left: Sequence[Target]) -> str:
    if not chosen:
        return "no production Scala changed"
    rest = f", {len(left)} more left to the weekly run: {' '.join(t.path for t in left)}" if left else ""
    return f"{len(chosen)} changed production Scala file(s){rest}"


class Lookups(NamedTuple):
    """The plan's answers from GitHub over the selection ({module: mutate entries}): each module's earlier report for the
    killer-first order ({module: {name, run}}), and the reports whose coverage narrows its specs ({module: [{name, run}]})."""
    previous: Callable[[Mapping[str, List[str]]], Mapping[str, Mapping[str, str]]]
    coverage: Callable[[Mapping[str, List[str]]], Mapping[str, List[Mapping[str, str]]]]


NO_LOOKUPS = Lookups(lambda _: {}, lambda _: {})


def plan_lines(base: Optional[str], head: str, changed: Sequence[str], most: int, lookups: Lookups = NO_LOOKUPS,
               ranges: Mapping[str, Tuple[Range, ...]] = {}, tests: Mapping[str, List[str]] = {}) -> List[str]:
    """The plan's GITHUB_OUTPUT lines over the range's changed paths (`base` None: no range to read); `lookups` answer each
    selected module's earlier reports from the selection; `tests` the suites each module's changed test sources declare."""
    if not base:
        return ["run=false", f"range=..{head}", "selection={}", "integration=false", "previous={}", "coverage={}",
                "why=no base to diff against"]
    chosen, left = selected(changed, most, ranges)
    integration = any(t.module in code_reports.INTEGRATION_MODULES for t in chosen)
    grouped = by_module(chosen)
    rows = lookups.coverage(grouped)
    coverage = {m: {"rows": list(rows.get(m, [])), "tests": sorted(tests.get(m, []))} for m in grouped}
    return [f"run={str(bool(chosen)).lower()}", f"range={base}..{head}",
            f"selection={json.dumps(grouped, separators=(',', ':'))}",
            f"integration={str(integration).lower()}",
            f"previous={json.dumps(lookups.previous(grouped), separators=(',', ':'))}",
            f"coverage={json.dumps(coverage, separators=(',', ':'))}",
            f"why={why_line(chosen, left)}"]


# ── the narrowed specs (pure) ────────────────────────────────────────────────────────────────────────────────────
TEST_TREES = ("src/test/scala/", "src/it/scala/")
PACKAGE = re.compile(r"^package\s+([\w.]+)\s*$", re.M)
TOP_LEVEL = re.compile(r"^(?:(?:final|abstract|sealed|private|case)\s+)*(?:class|object)\s+(\w+)", re.M)


def declared_suites(source: str) -> List[str]:
    """The fully qualified names of the classes and objects a test source declares at its top level (its chained
    `package` clauses joined): what Stryker's test filter matches a suite by."""
    package = ".".join(PACKAGE.findall(source))
    return [f"{package}.{name}" if package else name for name in TOP_LEVEL.findall(source)]


def changed_tests(changed: Sequence[str], source_of: Callable[[str], Optional[str]]) -> Dict[str, List[str]]:
    """{module: the suites its changed (added, modified, renamed) test and integration sources declare}: they run in a
    narrowed run whatever the earlier coverage says, so a test the range added is never left out."""
    found: Dict[str, List[str]] = {}
    for path in changed:
        module, _, rest = path.partition("/")
        source = source_of(path) if path.endswith(".scala") and rest.startswith(TEST_TREES) else None
        if module in code_reports.PRODUCTION_MODULES and source is not None:
            found.setdefault(module, []).extend(declared_suites(source))
    return found


def suite_of(test_file: str) -> str:
    """A report's test file key (the fork's: the suite's fully qualified name, `/` for `.`, plus `.scala`) as the suite."""
    return test_file[: -len(".scala")].replace("/", ".") if test_file.endswith(".scala") else test_file.replace("/", ".")


def covering_suites(report: str) -> Dict[str, Set[str]]:
    """{source path: the suites any of its mutants was covered or killed by} of a report.json."""
    parsed: Mapping[str, Any] = json.loads(report)
    names = {str(t.get("id")): suite_of(path) for path, entry in parsed.get("testFiles", {}).items()
             for t in entry.get("tests", [])}
    return {path: {names[i] for m in entry.get("mutants", []) for i in [*m.get("coveredBy", []), *m.get("killedBy", [])]
                   if i in names}
            for path, entry in parsed.get("files", {}).items()}


class Narrowing(NamedTuple):
    suites: Tuple[str, ...]  # none: every spec of the module
    note: str


def narrowed(entries: Sequence[str], reports: Sequence[str], tests: Sequence[str]) -> Narrowing:
    """THE NARROWED SPECS of one module's run: the suites the earlier reports (each a shard's or the module's) say covered
    any mutant of every selected file, plus the suites of the changed tests. A selected file no report holds, or one no
    suite covered, widens it to the whole module: narrowing never guesses."""
    covering: Dict[str, Set[str]] = {}
    for report in reports:
        covering.update(covering_suites(report))
    paths = sorted({e.split(":")[0] for e in entries})
    unknown = [p for p in paths if not covering.get(p)]
    if unknown:
        return Narrowing((), f"every spec: no earlier report's coverage of {' '.join(unknown)}")
    suites = sorted(set().union(*(covering[p] for p in paths)) | set(tests))
    return Narrowing(tuple(suites), f"{len(suites)} spec(s): the earlier coverage of the selected files"
                                    f"{f' and {len(set(tests))} changed' if tests else ''}")


def pinned_of(files: Files, module: str) -> Mapping[str, int]:
    """code_reports.SHARD_FILE's pinning of `module`'s sources (path -> shard); none when the file is missing."""
    shards = code_reports.SHARD_FILE
    return code_reports.pinned_shards(files.read_text(shards), module) if files.is_file(shards) else {}


def previous_row(files: Files, module: str, paths: Sequence[str]) -> str:
    """The weekly run's row whose report holds `module`'s selected `paths`: the module's own, or the pinned shard
    (code_reports.SHARD_FILE) holding most of them (the lowest on a tie; a path not pinned counts for none)."""
    count = code_reports.SHARDED_MODULES.get(module, 0)
    if not count:
        return module
    pinned = pinned_of(files, module)
    held = Counter(pinned[p] for p in (e.split(":")[0] for e in paths) if p in pinned)
    return f"{module}-{min(range(1, count + 1), key=lambda i: (-held[i], i))}of{count}"


def rows_of(files: Files, module: str, paths: Sequence[str]) -> List[str]:
    """Every weekly row whose report holds one of `module`'s selected `paths`: the module's own, or each pinned shard of
    them (a path not pinned is in none: the run then widens to every spec)."""
    count = code_reports.SHARDED_MODULES.get(module, 0)
    if not count:
        return [module]
    pinned = pinned_of(files, module)
    return [f"{module}-{i}of{count}" for i in sorted({pinned[p] for p in (e.split(":")[0] for e in paths) if p in pinned})]


def coverage_of(files: Files, gh: tool_github.GitHub, repository: str, run: str, selection: Mapping[str, List[str]]
                ) -> Mapping[str, List[Mapping[str, str]]]:
    """{module: [{name, run}]} of the rows holding its selected files whose last report some other run keeps."""
    names = {module: rows_of(files, module, paths) for module, paths in selection.items()}
    kept = code_reports.previous_runs(gh, repository, run, sorted({n for row in names.values() for n in row}))
    return {module: [{"name": n, "run": kept[n]} for n in row if kept.get(n)] for module, row in names.items()}


def previous_of(files: Files, gh: tool_github.GitHub, repository: str, run: str, selection: Mapping[str, List[str]]
                ) -> Mapping[str, Mapping[str, str]]:
    """{module: {name, run}} of each selected module's row whose last report some other run still keeps (the weekly run's
    own lookup, code_reports.previous_runs)."""
    names = {module: previous_row(files, module, paths) for module, paths in selection.items()}
    kept = code_reports.previous_runs(gh, repository, run, list(names.values()))
    return {module: {"name": name, "run": kept[name]} for module, name in names.items() if kept.get(name)}


# ── the report (pure) ────────────────────────────────────────────────────────────────────────────────────────────
def survivor_of(path: str, mutant: Mapping[str, Any]) -> Survivor:
    line = int(mutant.get("location", {}).get("start", {}).get("line", 0))
    return Survivor(path, line, str(mutant.get("status")), str(mutant.get("mutatorName", "")),
                    str(mutant.get("replacement", "")))


def survivors(report: str) -> Tuple[List[Survivor], Counter[str]]:
    """A stryker4s report.json's surviving mutants (by path, then line) and every mutant counted by status."""
    files: Mapping[str, Mapping[str, List[Mapping[str, Any]]]] = json.loads(report).get("files", {})
    mutants = [(path, m) for path, entry in files.items() for m in entry.get("mutants", [])]
    counts = Counter(str(m.get("status", "?")) for _, m in mutants)
    return sorted(survivor_of(p, m) for p, m in mutants if m.get("status") in SURVIVING), counts


def summary(found: Sequence[Survivor], counts: Counter[str], failed: Sequence[str]) -> List[str]:
    """The Markdown job summary: the totals, a failed module's line, then the survivors a file and each survivor."""
    totals = ", ".join(f"{s} {counts[s]}" for s in sorted(counts)) or "none"
    lines = ["### Mutation testing of the changed files (a report: the weekly run is the gate)", "", f"mutants: {totals}"]
    if failed:
        lines.append(f"**sbt failed or wrote no report for: {' '.join(failed)}**")
    if not found:
        return [*lines, "", "no surviving mutants"]
    per_file = Counter(s.path for s in found)
    return [*lines, "", "| file | surviving |", "|---|---|", *(f"| {p} | {n} |" for p, n in sorted(per_file.items())),
            "", "```", *(f"{s.path}:{s.line}\t{s.status}\t{s.mutator}\t{s.replacement}" for s in found), "```"]


def warnings_of(found: Sequence[Survivor]) -> List[str]:
    """A GitHub warning a surviving file, at its first survivor's line."""
    first: Dict[str, Survivor] = {}
    for s in found:
        first.setdefault(s.path, s)
    counts = Counter(s.path for s in found)
    return [f"::warning file={p},line={s.line},title=surviving mutants::{counts[p]} surviving mutant(s), first: "
            f"{s.mutator} -> {s.replacement}" for p, s in sorted(first.items())]


def tsv(found: Sequence[Survivor]) -> str:
    return "".join(f"{s.path}\t{s.line}\t{s.status}\t{s.mutator}\t{s.replacement}\n" for s in found)


def outcome(results: Sequence[Tuple[str, Optional[List[str]]]]) -> Tuple[int, List[str], str]:
    """(exit status, the lines to print, survivors.tsv) of each module's reports (None: its sbt failed or wrote none)."""
    failed = [module for module, texts in results if texts is None]
    read = [survivors(text) for _, texts in results for text in texts or ()]
    found = sorted(s for more, _ in read for s in more)
    counts = sum((c for _, c in read), Counter[str]())
    return (1 if failed else 0), [*warnings_of(found), *summary(found, counts, failed)], tsv(found)


# ── the edges ────────────────────────────────────────────────────────────────────────────────────────────────────
def workflow_runs(github: tool_github.GitHub, repo: str) -> Optional[List[Dict[str, Any]]]:
    """The workflow's newest runs on main, newest first; None when gh could not list them (the fallback base then)."""
    answer = github.json(["run", "list", "--repo", repo, "--workflow", WORKFLOW, "--branch", "main", "--limit", "30",
                          "--json", "headSha,conclusion"], 60)
    return answer if isinstance(answer, list) else None


def modified_ranges(git: GitRepo, base: str, head: str) -> Dict[str, Tuple[Range, ...]]:
    """The added or modified line ranges of each file the range modified (an added file is no entry: it is mutated whole)."""
    return {p: changed_ranges(git.show(base, p), git.show(head, p) or "") for p in git.changed(base, head, "M")}


def cmd_plan(argv: List[str], git: GitRepo, runs: Runs, files: Files, runner: Runner, env: Mapping[str, str]) -> int:
    parser = argparse.ArgumentParser(prog="mutation-changed plan")
    parser.add_argument("--head", required=True)
    parser.add_argument("--base", default="")
    parser.add_argument("--fallback", default="")
    parser.add_argument("--max-files", type=int, default=MAX_FILES)
    parser.add_argument("--repository", default="", help="O/R: look up each module's previous report there")
    parser.add_argument("--run", default="", help="this run's id, whose own artifacts are no previous report")
    args = parser.parse_args(argv)
    gh = tool_github.GitHub(runner, env, files)
    lookups = Lookups(lambda selection: previous_of(files, gh, args.repository, args.run, selection),
                      lambda selection: coverage_of(files, gh, args.repository, args.run, selection)
                      ) if args.repository else NO_LOOKUPS
    base = args.base or newest_covered(runs(), lambda sha: git.is_ancestor(sha, args.head)) or args.fallback
    valid = base if base and git.resolve(base) else None
    ranged = modified_ranges(git, valid, args.head) if valid else {}
    every = git.changed(valid, args.head, "ACMR") if valid else []
    changed = [p for p in every if ranged.get(p, True)]  # () is a deletion only
    tests = changed_tests(every, lambda path: git.show(args.head, path))
    print("\n".join(plan_lines(valid, args.head, changed, args.max_files, lookups, ranged, tests)))
    return 0


def reports_in(files: Files) -> Set[str]:
    found = files.under(code_reports.REPORTS) if files.is_dir(code_reports.REPORTS) else []
    return {p for p in found if os.path.basename(p) == "report.json"}


def run_args(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog="mutation-changed run")
    parser.add_argument("--selection", required=True)
    parser.add_argument("--concurrency", type=int, default=2)
    parser.add_argument("--out", default=OUT)
    parser.add_argument("--previous", default="{}", help="JSON {module: {name, run}} of earlier reports to download")
    parser.add_argument("--repository", default="", help="O/R the earlier reports' runs are of")
    parser.add_argument("--coverage", default="",
                        help="the plan's JSON {module: {rows: [{name, run}], tests: [suite]}}: narrow each module's specs "
                             "to those the rows' reports say cover its files, plus the changed tests (none: every spec)")
    mutation_tuning.compile_flag(parser)
    code_reports.sbt_flags(parser, os.path.join(code_reports.TOOLS, "target", "mutation-changed.log"))
    return parser.parse_args(argv)


class ModuleRun(NamedTuple):
    module: str
    commands: List[str]
    note: str  # which specs it runs, for the summary


def module_runs(selection: str, concurrency: int, previous: Mapping[str, Optional[str]],
                narrowings: Mapping[str, Narrowing], compile_mode: mutation_tuning.CompileMode) -> List[ModuleRun]:
    """Each selected module (the weekly run's order) and the sbt commands mutating its files with the weekly settings;
    `previous` each module's earlier report.json, handed to the fork; `narrowings` the specs a module runs (none named:
    every spec)."""
    chosen: Mapping[str, List[str]] = json.loads(selection)
    every = Narrowing((), "every spec")
    return [ModuleRun(m, code_reports.mutation_commands(m, str(concurrency), chosen[m], previous.get(m),
                                                        tuning=mutation_tuning.Tuning(compile_mode, narrowing.suites)),
                      narrowing.note)
            for m in code_reports.PRODUCTION_MODULES if chosen.get(m)
            for narrowing in [narrowings.get(m, every)]]


def specs_lines(planned: Sequence[ModuleRun]) -> List[str]:
    """The summary's line naming the specs each module ran."""
    return ["", "specs run: " + "; ".join(f"{r.module} {r.note}" for r in planned)]


COVERAGE_DIRECTORY = os.path.join("target", "coverage-reports", "{}")


def coverage_downloads(coverage: str, repository: str, env: Mapping[str, str]) -> Dict[str, Command]:
    """Each row the plan's `coverage` names (once, however many modules share it) and its report's download."""
    wanted: Mapping[str, Mapping[str, Any]] = json.loads(coverage) if coverage else {}
    rows = {row["name"]: row["run"] for entry in wanted.values() for row in entry.get("rows", [])}
    return {name: download_command(run, name, COVERAGE_DIRECTORY.format(name), repository, env)
            for name, run in sorted(rows.items())}


def narrowings_of(coverage: str, selection: str, reports: Mapping[str, Optional[str]]) -> Dict[str, Narrowing]:
    """Each module's narrowed specs from the plan's `coverage` and the rows' report.json texts (None: not downloaded,
    so its files widen that module to every spec)."""
    wanted: Mapping[str, Mapping[str, Any]] = json.loads(coverage) if coverage else {}
    chosen: Mapping[str, List[str]] = json.loads(selection)
    return {module: narrowed(chosen.get(module, []),
                             [text for row in entry.get("rows", []) for text in [reports.get(row["name"])] if text],
                             entry.get("tests", []))
            for module, entry in wanted.items()}


def coverage_narrowings(files: Files, runner: Runner, env: Mapping[str, str], repository: str, coverage: str,
                        selection: str) -> Dict[str, Narrowing]:
    """Each module's narrowed specs, every row's report downloaded (`gh run download`) first."""
    downloads = coverage_downloads(coverage, repository, env)
    for command in downloads.values():
        runner.run(command)
    return narrowings_of(coverage, selection, {name: newest_text(files, COVERAGE_DIRECTORY.format(name)) for name in downloads})


def download_command(run: str, name: str, directory: str, repository: str, env: Mapping[str, str]) -> Command:
    """The `gh run download` of row `name`'s report artifact kept by `run`, into `directory`."""
    return Command(["gh", "run", "download", run, "--repo", repository, "-n", f"mutation-report-{name}", "-D", directory], env)


def download_commands(wanted: str, repository: str, env: Mapping[str, str]) -> Dict[str, Command]:
    """Each module's `gh run download` of the earlier report `wanted` ({module: {name, run}}) names, into its directory."""
    return {module: download_command(entry["run"], entry["name"], PREVIOUS_DIRECTORY.format(module), repository, env)
            for module, entry in json.loads(wanted).items()}


def newest_text(files: Files, directory: str) -> Optional[str]:
    """The text of the newest report.json under `directory`, None for none."""
    report = newest_report(files, directory)
    return files.read_text(report) if report else None


def newest_path(files: Files, directory: str) -> Optional[str]:
    """The path of the newest report.json under `directory`, None for none."""
    report = newest_report(files, directory)
    return files.path(report) if report else None


def downloaded_reports(files: Files, runner: Runner, env: Mapping[str, str], repository: str, wanted: str
                       ) -> Dict[str, Optional[str]]:
    """Each module's earlier report.json (path), its artifact downloaded; None where the download failed or held none:
    that module only loses the order."""
    commands = download_commands(wanted, repository, env)
    for command in commands.values():
        runner.run(command)
    return {module: newest_path(files, PREVIOUS_DIRECTORY.format(module)) for module in commands}


def mutated(files: Files, run: Callable[[Sequence[str]], int], commands: Sequence[str], tuning: mutation_tuning.Tuning
            ) -> Optional[List[str]]:
    """The report.json texts one module's Stryker run wrote; None when sbt failed or wrote none."""
    before = reports_in(files)
    mutation_tuning.fresh_static_copy(files, tuning)
    status = run(commands)
    written = sorted(reports_in(files) - before)
    return [files.read_text(p) for p in written] if status == 0 and written else None


def cmd_run(argv: List[str], files: Files, runner: Runner, env: Mapping[str, str]) -> int:
    args = run_args(argv)
    sbt, jvm_env = code_reports.sbt_program(args.sbt), code_reports.capped(env, args.cores)
    run: Callable[[Sequence[str]], int] = lambda commands: code_reports.run_then_clear(runner, sbt, jvm_env, args.log, commands)
    earlier = downloaded_reports(files, runner, env, args.repository, args.previous)
    compile_mode = mutation_tuning.CompileMode(args.compile)
    narrowings = coverage_narrowings(files, runner, env, args.repository, args.coverage, args.selection)
    planned = module_runs(args.selection, args.concurrency, earlier, narrowings, compile_mode)
    results = [(r.module, mutated(files, run, r.commands, mutation_tuning.Tuning(compile_mode))) for r in planned]
    status, lines, table = outcome(results)
    lines += specs_lines(planned)
    files.write_text(os.path.join(args.out, "survivors.tsv"), table)
    print("\n".join(lines))
    return status


COMMANDS = ("plan", "run")


def main(argv: List[str], files: Files, runner: Runner, git: GitRepo, runs: Runs, env: Mapping[str, str]) -> int:
    command = argv[0] if argv[:1] and argv[0] in COMMANDS else ""
    if command == "plan":
        return cmd_plan(argv[1:], git, runs, files, runner, env)
    if command == "run":
        return cmd_run(argv[1:], files, runner, env)
    print(f"usage: mutation-changed {' | '.join(COMMANDS)} (see {__file__})", file=sys.stderr)
    return 2


if __name__ == "__main__":
    environment = dict(machine.environment())
    disk = Files(LocalDisk(), code_reports.TOOLS)
    github = tool_github.GitHub.here(disk)
    repo = environment.get("GITHUB_REPOSITORY", "pawelkrupinski/movies")
    sys.exit(main(sys.argv[1:], disk, SubprocessRunner(), SubprocessGitRepo(Git.here(code_reports.TOOLS)),
                  lambda: workflow_runs(github, repo), environment))
