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
      `yield=true|false` (a Code reports run is queued or running: `run` is then false and the range is left to the next pass; never with --base),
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
      incremental when the workflow restored an earlier run's. Both on in the workflow since 2026-12-29, measured against a
      run without them (docs/design/mutation-speedup.md). --coverage-analysis perTest and --mutant-order longest-first:
      the fork's 1.1.2-bitcashier.11 settings (mutation_tuning; perTest runs each test alone since .12), off unless a dispatch asks.

THE SELECTION is pure (`selected`): a changed, added or renamed `<module>/src/main/scala/**.scala` of a module the weekly
run mutates (code_reports.PRODUCTION_MODULES: geodata, the kits and the test trees never). A `Target` is the changed
LINE RANGES of its file (the stryker4s fork's `path:10-20` entries, 1.1.2-bitcashier.10: only the mutants overlapping a
range are made): the lines the range added or modified, hunks merged by the diff (`changed_ranges`); a file new in the
range is mutated whole, and one whose range only deleted lines is left out (nothing of it to mutate).
"""
from __future__ import annotations

import argparse
import datetime
import difflib
import json
import os
import sys
from collections import Counter
from typing import Any, Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import code_reports  # noqa: E402
import mutation_narrowing  # noqa: E402
import mutation_tuning  # noqa: E402
from mutation_check import newest_report  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_git import Git, GitRepo, SubprocessGitRepo  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402
from vcs import tool_github  # noqa: E402

WORKFLOW = "mutation-changed.yml"
REPORTS_WORKFLOW = "code-reports.yml"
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


def newest_covered(runs: Optional[Sequence[Mapping[str, Any]]], is_ancestor: Callable[[str], bool],
                   yielded: Callable[[Mapping[str, Any]], bool] = lambda _: False) -> Optional[str]:
    """The head of the newest successful run (`runs` newest first) that is an ancestor of the head and did not yield (a
    yielded run mutated nothing, so it covers nothing); None when none is. `yielded` is asked lazily, newest first."""
    ok = (r for r in runs or () if r.get("conclusion") == "success" and r.get("headSha"))
    return next((str(r["headSha"]) for r in ok if is_ancestor(str(r["headSha"])) and not yielded(r)), None)


YIELD_STATUSES = ("queued", "in_progress", "waiting", "pending", "requested")
YIELD_MAX_AGE = datetime.timedelta(hours=48)  # a full run older than this holds nothing back (it ran 35 h and kept going)


def should_yield(reports_runs: Optional[Sequence[Mapping[str, Any]]], now: datetime.datetime) -> bool:
    """THE YIELD RULE (the owner, 2026-12-31): the per-landing pass leaves the measure lane to a Code reports run that is
    queued or running and younger than YIELD_MAX_AGE; its range is then covered by the next pass (newest_covered skips a
    yielded run, and Code reports' completion triggers one). Unknown (gh failed) never yields."""
    def young(run: Mapping[str, Any]) -> bool:
        created = datetime.datetime.fromisoformat(str(run.get("createdAt", "")).replace("Z", "+00:00"))
        return now - created < YIELD_MAX_AGE
    return any(r.get("status") in YIELD_STATUSES and young(r) for r in reports_runs or () if r.get("createdAt"))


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
                          "--json", "databaseId,headSha,conclusion"], 60)
    return answer if isinstance(answer, list) else None


def reports_runs(github: tool_github.GitHub, repo: str) -> Optional[List[Dict[str, Any]]]:
    """The newest Code reports runs (any branch: a dispatch holds the lane too); None when gh could not list them."""
    answer = github.json(["run", "list", "--repo", repo, "--workflow", REPORTS_WORKFLOW, "--limit", "10",
                          "--json", "status,createdAt"], 60)
    return answer if isinstance(answer, list) else None


def run_yielded(github: tool_github.GitHub, repo: str, run: Mapping[str, Any]) -> bool:
    """Whether the run's `yielded` job ran: it left its range to the next pass."""
    answer = github.json(["run", "view", str(run.get("databaseId")), "--repo", repo, "--json", "jobs"], 60)
    jobs = answer.get("jobs", []) if isinstance(answer, dict) else []
    return any(j.get("name") == "yielded" and j.get("conclusion") == "success" for j in jobs)


def modified_ranges(git: GitRepo, base: str, head: str) -> Dict[str, Tuple[Range, ...]]:
    """The added or modified line ranges of each file the range modified (an added file is no entry: it is mutated whole)."""
    return {p: changed_ranges(git.show(base, p), git.show(head, p) or "") for p in git.changed(base, head, "M")}


def planned_lines(git: GitRepo, base: str, args: argparse.Namespace, lookups: Lookups) -> List[str]:
    """The plan's lines over the range from `base` (when it resolves) to the head."""
    valid = base if base and git.resolve(base) else None
    ranged = modified_ranges(git, valid, args.head) if valid else {}
    every = git.changed(valid, args.head, "ACMR") if valid else []
    changed = [p for p in every if ranged.get(p, True)]  # () is a deletion only
    tests = mutation_narrowing.changed_tests(every, lambda path: git.show(args.head, path))
    return plan_lines(valid, args.head, changed, args.max_files, lookups, ranged, tests)


def yield_lines(lines: Sequence[str], yields: bool) -> List[str]:
    """The plan's lines with `yield=` first; a yielding plan runs nothing."""
    return [f"yield={str(yields).lower()}", *("run=false" if yields and line == "run=true" else line for line in lines)]


def cmd_plan(argv: List[str], git: GitRepo, runs: Runs, files: Files, runner: Runner, env: Mapping[str, str],
             edges: "Edges") -> int:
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
    base = args.base or newest_covered(runs(), lambda sha: git.is_ancestor(sha, args.head),
                                       edges.yielded) or args.fallback
    lines = planned_lines(git, base, args, lookups)
    # A dispatch with a base is by hand: it never yields.
    yields = not args.base and lines[0] == "run=true" and should_yield(edges.reports_runs(), edges.now())
    print("\n".join(yield_lines(lines, yields)))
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
                narrowings: Mapping[str, mutation_narrowing.Narrowing], tuning: mutation_tuning.Tuning) -> List[ModuleRun]:
    """Each selected module (the weekly run's order) and the sbt commands mutating its files with the weekly settings;
    `previous` each module's earlier report.json, handed to the fork; `narrowings` the specs a module runs (none named:
    every spec)."""
    chosen: Mapping[str, List[str]] = json.loads(selection)
    every = mutation_narrowing.Narrowing((), "every spec")
    return [ModuleRun(m, code_reports.mutation_commands(m, str(concurrency), chosen[m], previous.get(m),
                                                        tuning=tuning._replace(tests=narrowing.suites)),
                      narrowing.note)
            for m in code_reports.PRODUCTION_MODULES if chosen.get(m)
            for narrowing in [narrowings.get(m, every)]]


def specs_lines(planned: Sequence[ModuleRun]) -> List[str]:
    """The summary's line naming the specs each module ran."""
    return ["", "specs run: " + "; ".join(f"{r.module} {r.note}" for r in planned)]


COVERAGE_DIRECTORY = os.path.join("target", "coverage-reports", "{}")


def coverage_downloads(coverage: str, repository: str, env: Mapping[str, str]) -> Dict[str, Command]:
    """Each row the plan's `coverage` names (once, however many modules share it) and its report's download."""
    return {name: download_command(run, name, COVERAGE_DIRECTORY.format(name), repository, env)
            for name, run in mutation_narrowing.coverage_rows(coverage).items()}


def coverage_narrowings(files: Files, runner: Runner, env: Mapping[str, str], repository: str, coverage: str,
                        selection: str) -> Dict[str, mutation_narrowing.Narrowing]:
    """Each module's narrowed specs, every row's report downloaded (`gh run download`) first."""
    downloads = coverage_downloads(coverage, repository, env)
    for command in downloads.values():
        runner.run(command)
    return mutation_narrowing.narrowings_of(coverage, selection, {name: newest_text(files, COVERAGE_DIRECTORY.format(name)) for name in downloads})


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
    tuning = mutation_tuning.tuning_of(args)
    narrowings = coverage_narrowings(files, runner, env, args.repository, args.coverage, args.selection)
    planned = module_runs(args.selection, args.concurrency, earlier, narrowings, tuning)
    results = [(r.module, mutated(files, run, r.commands, tuning)) for r in planned]
    status, lines, table = outcome(results)
    lines += specs_lines(planned)
    files.write_text(os.path.join(args.out, "survivors.tsv"), table)
    print("\n".join(lines))
    return status


COMMANDS = ("plan", "run")


class Edges(NamedTuple):
    """What the plan asks of GitHub and the clock beyond its own runs: Code reports' runs, whether a run yielded, now."""
    reports_runs: Runs
    yielded: Callable[[Mapping[str, Any]], bool]
    now: Callable[[], datetime.datetime]


NO_EDGES = Edges(lambda: None, lambda _: False, lambda: datetime.datetime.now(datetime.timezone.utc))


def main(argv: List[str], files: Files, runner: Runner, git: GitRepo, runs: Runs, env: Mapping[str, str],
         edges: Edges = NO_EDGES) -> int:
    command = argv[0] if argv[:1] and argv[0] in COMMANDS else ""
    if command == "plan":
        return cmd_plan(argv[1:], git, runs, files, runner, env, edges)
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
                  lambda: workflow_runs(github, repo), environment,
                  Edges(lambda: reports_runs(github, repo), lambda run: run_yielded(github, repo, run), NO_EDGES.now)))
