#!/usr/bin/env python3
"""THE GATING CHECKS REGISTRY: a check gates only once it has been green (ci-failures-2026-10-30, recommendation 5).

WHY. 22 red runs and ~35 red hours in the five days to 2026-10-30 came from checks that landed red: the convergence flip
gate (33 h, E9), agentctl's CI enabled with Linux-only failures, a lint born against a test it already failed, and 24
`measure` runs wasted on a workflow's own lints. Convergence adopted "a new check lands green" on 10-29 (5e848677b, the
drift gate's commit rules); this generalises it to every check THE GATE (Main, Identity model convergence and, since
2026-11-08, Identity takes on main)
reads: a gate workflow, and a job in one (a reusable workflow's included: they run under the caller's run).

.github/gating-checks.tsv lists them, one row each, with the run that PROVED it green:

    kind      workflow                        name                      proven   note
    workflow  main.yml                        -                         2701     the gate itself
    job       main.yml                        test (heavy1)             2690
    job       main.yml                        ci                        aggregate   fails only when a job it runs does
    job       identity-takes.yml              takes (germany)           unproven  born 2026-11-08, owner: ...

  - `proven` is the run NUMBER (the #n of its URL) of a green run on main in which the check ran and passed; `aggregate`
    marks a job that fails only because one it waits on did (a reusable call's wrapper, timings, a verdict job);
    `unproven` a check that has not had its green run yet.
  - AN UNPROVEN CHECK REPORTS, IT DOES NOT GATE: a gate run red only in unproven jobs (and the aggregates that follow
    them) is no red for the push gate (the hook's red gate, scripts/lib/pre_push_hook/pre_push_gate.py, asks `report-only`). Its red is still listed --
    and still somebody's -- but no push waits on it.
  - `lint` holds the registry to the workflows: every job a gate workflow (or a workflow it calls) defines has a row,
    every row names a job that exists, and every gate workflow the hook reads has a `workflow` row -- proven, or
    `unproven` with its owner until its first green run (its jobs' rows unproven too, so its red reports). A new job or
    gate workflow therefore lands
    WITH its row, as `unproven`; RegistryCoverage runs it in the unit rows and the hook's `newchecks` check.
  - `sync` makes the job rows follow the workflows: a job with no row gets one, `unproven` (its owner: --owner, else
    git's user.name), and a row naming no job goes. scripts/hooks/pre-commit runs it, so a new job lands WITH its row
    and nobody edits the registry by hand for it; `lint` still fails a registry the hook did not see.
  - `prove --run <run id>` records a green gate run: every job that ran green in it and is unproven or
    missing gets that run's number. Run it after the first green run of a new check, and commit the registry.

usage: gating_checks.py lint [--root DIR]
       gating_checks.py sync [--root DIR] [--owner NAME]
       gating_checks.py report-only --workflow-file F (--run RUN_ID | --jobs-json FILE)
       gating_checks.py prove --workflow-file F (--run RUN_ID --number N | --jobs-json FILE --number N)
Exit: lint 0 clean / 1 problems; report-only 0 when the run's red is report-only, 1 when it gates, 2 unreadable.
Tested by gating_checks_test.py.
"""

from __future__ import annotations

import fnmatch
import functools
import json
import os
import re
import subprocess
import sys
from typing import Any, Callable, Mapping, Optional

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402

REGISTRY = ".github/gating-checks.tsv"
HEADER = "kind\tworkflow\tname\tproven\tnote"
Row = dict[str, Any]   # one registry row: kind, workflow, name, proven, note, line
GATE_WORKFLOWS = ("main.yml", "identity-model-convergence.yml", "identity-takes.yml")
GATE = "scripts/lib/pre_push_hook/pre_push_gate.py"  # the hook's red gate: its GATING_WORKFLOW_FILES line
EXPR = re.compile(r"\$\{\{.*?\}\}")
CALL = re.compile(r"^\s+uses:\s*\./\.github/workflows/(\S+\.ya?ml)\s*$", re.M)



def parse_rows(text: str, path: str) -> list[Row]:
    """The registry's rows (kind, workflow, name, proven[, note], and the line they sit on) of its `text`; a row of
    fewer than four columns is an error naming `path` and the line."""
    rows = []
    for n, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#") or line == HEADER:
            continue
        cols = line.split("\t")
        if len(cols) < 4:
            raise ValueError(f"{path}:{n}: {len(cols)} column(s), want kind, workflow, name, proven[, note]")
        rows.append({"kind": cols[0], "workflow": cols[1], "name": cols[2], "proven": cols[3],
                     "note": cols[4] if len(cols) > 4 else "", "line": n})
    return rows


def load(path: str) -> list[Row]:
    return parse_rows(ci_machine.read_text(path), path)


def rendered(text: str, rows: list[Row]) -> str:
    """The registry file of `rows`, under the `#` comment lines of the file `text` it replaces."""
    head = [l for l in text.splitlines() if l.startswith("#")]
    body = ["\t".join([r["kind"], r["workflow"], r["name"], r["proven"], r.get("note", "")]).rstrip("\t") for r in rows]
    return "\n".join(head + [HEADER] + body) + "\n"


def save(path: str, rows: list[Row]) -> None:
    ci_machine.write_text(path, rendered(ci_machine.read_text(path), rows))


def is_proven(row: Row) -> bool:
    return row["proven"].isdigit()


# ── the workflows ───────────────────────────────────────────────────────────────────────────────────────────────────
def jobs_block(text: str) -> list[str]:
    lines = text.splitlines()
    try:
        start = next(i for i, l in enumerate(lines) if l.rstrip() == "jobs:")
    except StopIteration:
        return []
    return lines[start + 1:]


JOB_KEY = re.compile(r"^    ([A-Za-z][\w-]*):\s*$")


def _split_jobs(lines: list[str]) -> list[tuple[str, list[str]]]:
    """(key, own lines) of each job under `jobs:`, up to the first top-level line that is no comment."""
    jobs: list[tuple[str, list[str]]] = []
    for line in lines:
        m = JOB_KEY.match(line)
        if m:
            jobs.append((m.group(1), []))
        elif line and not line.startswith((" ", "#")):
            break
        elif jobs:
            jobs[-1][1].append(line)
    return jobs


def _job_name(key: str, body: list[str]) -> str:
    """The job's `name:`, else its key: github.com names each row of a matrix job without one `<key> (<matrix values>)`."""
    default = f"{key} (*)" if any(re.match(r"^            matrix:", l) for l in body) else key
    return next((re.sub(r"^\s+name:\s*", "", l).strip().strip("'\"") for l in body
                 if re.match(r"^        name:\s*\S", l)), default)


def yaml_jobs(text: str) -> list[tuple[str, str, str]]:
    """(key, display-name template, the job's own lines) of each top-level job: its `name:`, else its key (`<key> (*)` for a
    matrix job, whose rows github.com names off the matrix vector)."""
    return [(key, _job_name(key, body), "\n".join(body)) for key, body in _split_jobs(jobs_block(text))]


def glob_of(template: str) -> str:
    return EXPR.sub("*", template)


def read_workflow(root: str, file: str) -> str:
    return ci_machine.read_text(os.path.join(root, ".github/workflows", file))


def workflow_globs(read: Callable[[str], str], file: str, seen: frozenset[str] = frozenset()) -> list[str]:
    """Every job-name glob a run of `file` shows: its own jobs and, for a reusable call, the called workflow's (`read`
    gives a workflow file's text by name)."""
    globs = []
    for _key, name, body in yaml_jobs(read(file)):
        globs.append(glob_of(name))
        call = CALL.search(body)
        if call and call.group(1) not in seen:
            globs += workflow_globs(read, call.group(1), seen | {file})
    return globs


def gate_files_in(text: str) -> list[str]:
    """The workflow files of the hook's `GATING_WORKFLOW_FILES = (...)` line in `text` ([] without one)."""
    m = re.search(r"^GATING_WORKFLOW_FILES\b[^=\n]*=\s*\(([^)]*)\)", text, re.M)
    return re.findall(r'"([^"]+)"', m.group(1)) if m else []


def hook_gate_files(root: str) -> list[str]:
    try:
        text = ci_machine.read_text(os.path.join(root, GATE))
    except OSError:
        return list(GATE_WORKFLOWS)
    return gate_files_in(text)


def _matches_any(name: str, globs: list[str]) -> bool:
    return any(fnmatch.fnmatchcase(name, g) for g in globs)


def _one_row_problems(r: Row) -> list[str]:
    """What a row gets wrong on its own: its kind, its proven column, an unproven row's note."""
    problems = []
    if r["kind"] not in ("workflow", "job"):
        problems.append(f"line {r['line']}: kind {r['kind']!r} (workflow or job)")
    if not (is_proven(r) or r["proven"] in ("unproven", "aggregate")):
        problems.append(f"line {r['line']}: proven {r['proven']!r} (a run number, `aggregate` or `unproven`)")
    if r["proven"] == "unproven" and not r["note"].strip():
        problems.append(f"line {r['line']}: an unproven row says who owns it and why: {r['name']}")
    return problems


def _row_problems(rows: list[Row]) -> list[str]:
    """What the rows of the registry get wrong: each on its own, and a key given twice."""
    problems = [p for r in rows for p in _one_row_problems(r)]
    keys = [(r["kind"], r["workflow"], r["name"]) for r in rows]
    return problems + [f"twice: {k}" for k in sorted({k for k in keys if keys.count(k) > 1})]


def _gate_workflow_problems(files: list[str], rows: list[Row]) -> list[str]:
    """A gate workflow (of the hook's `files`) lands with its row `unproven` (owner and why) and reports until its first
    green run proves it. A hook whose list cannot be read is a problem, never "no gate workflow" (that passed every registry)."""
    if not files:
        return [f"{GATE}: no GATING_WORKFLOW_FILES = (\"...\", ...) line to read the gate workflows from"]
    return [f"{file} gates pushes (the hook's GATING_WORKFLOW_FILES, scripts/lib/pre_push_hook/pre_push_gate.py) but "
            "has no `workflow` row (proven, or `unproven` with its owner until its first green run)"
            for file in files
            if not any(r["kind"] == "workflow" and r["workflow"] == file and r["proven"] != "aggregate" for r in rows)]


def _job_problems(read: Callable[[str], str], rows: list[Row], file: str) -> list[str]:
    try:
        return job_row_problems(file, workflow_globs(read, file), rows)
    except OSError as e:
        return [f"{file}: cannot read it ({e.strerror})"]


def job_row_problems(file: str, globs: list[str], rows: list[Row]) -> list[str]:
    """The jobs `file` runs (their name `globs`) against the registry's job rows of it: each has a row, each row a job."""
    named = [r["name"] for r in rows if r["kind"] == "job" and r["workflow"] == file]
    missing = [f"{file}: job {g!r} has no row: add it as `unproven` (with its owner) until a green run proves it"
               for g in globs if not any(fnmatch.fnmatchcase(n, g) for n in named)]
    stale = [f"{file}: row {n!r} names no job the workflow runs: remove it" for n in named if not _matches_any(n, globs)]
    return missing + stale


def lint_problems(rows: list[Row], gate_files: list[str], read: Callable[[str], str]) -> list[str]:
    """Everything the registry's rows and the gate workflows (read through `read`) get wrong."""
    problems = _row_problems(rows) + _gate_workflow_problems(gate_files, rows)
    for file in GATE_WORKFLOWS:
        problems += _job_problems(read, rows, file)
    return problems


def lint(root: str) -> list[str]:
    try:
        rows = load(os.path.join(root, REGISTRY))
    except (OSError, ValueError) as e:
        return [str(e)]
    return lint_problems(rows, hook_gate_files(root), functools.partial(read_workflow, root))


def registry_name(name: str) -> str:
    """The registry's name of a run's job: github.com names a called workflow's job `<caller job> / <job>` (`leg
    (germany) / takes (germany)`, `timings / report (timings)`), and the registry names the job, as its workflow writes it."""
    return name.split(" / ")[-1]


# ── a red run: does it gate? ────────────────────────────────────────────────────────────────────────────────────────
def row_state(state: dict[str, str], name: str) -> str:
    """The registry's state of a run's job: its row by name, else a pattern row (`takes (*)`) it matches; `missing` for a
    job with no row at all, which GATES (only an explicit `unproven` row reports)."""
    for n in (name, registry_name(name)):
        if n in state:
            return state[n]
    for pattern, proven in state.items():
        if "*" in pattern and fnmatch.fnmatchcase(registry_name(name), pattern):
            return proven
    return "missing"


def _failed_names(jobs: list[Row]) -> list[str]:
    return [j["name"] for j in jobs if j.get("conclusion") in ("failure", "timed_out")]


def _report_verdict(proven: list[tuple[str, str]]) -> tuple[bool, str]:
    """(report only?, why) of the failed jobs' registry states."""
    unproven = [n for n, p in proven if p == "unproven"]
    gating = [n for n, p in proven if p not in ("unproven", "aggregate")]
    if gating:
        return False, "gates: " + ", ".join(gating)
    if not unproven:
        return False, "only aggregates failed: " + ", ".join(n for n, _ in proven)
    return True, "report only, unproven: " + ", ".join(unproven)


def report_only(rows: list[Row], file: str, jobs: list[Row]) -> tuple[bool, str]:
    """(True, why) when every failed job of a red run is unproven -- or an aggregate following one -- and one is. A failed
    job with no registry row gates: a new job's row lands `unproven`, so a missing one is a lint miss, never a pass."""
    state = {r["name"]: r["proven"] for r in rows if r["kind"] == "job" and r["workflow"] == file}
    failed = _failed_names(jobs)
    if not failed:
        return False, "no failed job"
    return _report_verdict([(n, row_state(state, n)) for n in failed])


def run_jobs(run: str) -> list[Row]:
    out = ci_machine.run(["gh", "run", "view", run, "--json", "jobs"], check=True, capture_output=True, timeout=60).stdout
    return json.loads(out).get("jobs", [])


def _prove_job(rows: list[Row], file: str, job: Row, number: str) -> Optional[str]:
    """The registry name proven by a green job: its unproven row, or a new row for a job with none; None otherwise."""
    mine = [r for r in rows if r["kind"] == "job" and r["workflow"] == file]
    row = next((r for n in (job["name"], registry_name(job["name"])) for r in mine if r["name"] == n), None)
    if row is None:
        rows.append({"kind": "job", "workflow": file, "name": registry_name(job["name"]), "proven": number, "note": ""})
        return registry_name(job["name"])
    if row["proven"] != "unproven":
        return None
    row["proven"], row["note"] = number, ""
    return row["name"]


def prove(rows: list[Row], file: str, jobs: list[Row], number: str) -> list[str]:
    """Rows proven by green run `number`: its green jobs unproven or missing. Changed names."""
    proven = (_prove_job(rows, file, j, number) for j in jobs if j.get("conclusion") == "success")
    return [name for name in proven if name]


def _drop_stale(rows: list[Row], named: list[Row], file: str, globs: list[str]) -> list[str]:
    """Remove (and name) every row of `named` that matches no job glob."""
    stale = [r for r in named if not any(fnmatch.fnmatchcase(r["name"], g) for g in globs)]
    for r in stale:
        rows.remove(r)
    return [f"- {file}: {r['name']}" for r in stale]


def _add_missing(rows: list[Row], named: list[Row], file: str, globs: list[str], owner: str) -> list[str]:
    """Add (and name) an unproven row for every job glob that no row of `named` matches."""
    missing = [g for g in dict.fromkeys(globs) if not any(fnmatch.fnmatchcase(r["name"], g) for r in named)]
    rows += [{"kind": "job", "workflow": file, "name": g, "proven": "unproven",
              "note": f"added by gating_checks.py sync; owner: {owner}"} for g in missing]
    return [f"+ {file}: {g}" for g in missing]


def sync_rows(rows: list[Row], read: Callable[[str], str], owner: str) -> list[str]:
    """Add an unproven row for every gate job with none, drop every row naming no job (in place); the changes, as lines."""
    changed: list[str] = []
    for file in GATE_WORKFLOWS:
        globs = workflow_globs(read, file)
        named = [r for r in rows if r["kind"] == "job" and r["workflow"] == file]
        changed += _drop_stale(rows, named, file, globs)
        changed += _add_missing(rows, named, file, globs, owner)
    return changed


def sync(root: str, owner: str) -> list[str]:
    """`sync_rows` over the registry file, saved when it changed."""
    path = os.path.join(root, REGISTRY)
    rows = load(path)
    changed = sync_rows(rows, functools.partial(read_workflow, root), owner)
    if changed:
        save(path, rows)
    return changed


DOCSTRING = __doc__ or ""  # None under python -OO


def _parse(argv: list[str]) -> Optional[tuple[str, dict[str, str]]]:
    """(command, {--option: value}) of the arguments; None where an option has no value."""
    args = {"--root": "."}
    cmd, rest = (argv[0], argv[1:]) if argv else ("", [])
    while rest:
        if len(rest) < 2:
            return None
        args[rest[0]], rest = rest[1], rest[2:]
    return cmd, args


def _git_user(root: str) -> str:
    return ci_machine.run(["git", "-C", root, "config", "user.name"], capture_output=True).stdout.strip()


def _default_owner(root: str, env: Mapping[str, str]) -> str:
    """Who a synced row names when `--owner` does not: the checkout's git user, else $USER."""
    return _git_user(root) or env.get("USER", "unknown")


def _say_all(lines: list[str]) -> None:
    for line in lines:
        print(f"gating-checks: {line}", file=sys.stderr)


def _sync_command(args: dict[str, str], env: Mapping[str, str]) -> int:
    root = args["--root"]
    _say_all(sync(root, args.get("--owner") or _default_owner(root, env)))
    return 0


def _lint_command(args: dict[str, str]) -> int:
    problems = lint(args["--root"])
    _say_all(problems)
    return int(bool(problems))


def _jobs_of(args: dict[str, str]) -> list[Row]:
    """The jobs of the run: the `--jobs-json` file's, else the `--run`'s read through gh."""
    if "--jobs-json" not in args:
        return run_jobs(args["--run"])
    return json.loads(ci_machine.read_text(args["--jobs-json"])).get("jobs", [])


def number_of(args: dict[str, str]) -> Optional[str]:
    """The run's number (`--number`, digits), None when it is missing or not one."""
    number = args.get("--number") or ""
    return number if number.isdigit() else None


def proven_line(number: str, changed: list[str]) -> str:
    return f"proven by #{number}: " + (", ".join(changed) or "nothing new")


def _prove_command(rows: list[Row], file: str, jobs: list[Row], args: dict[str, str]) -> int:
    number = number_of(args)
    if number is None:
        print("gating-checks: prove needs --number <the run's #n>", file=sys.stderr)
        return 2
    changed = prove(rows, file, jobs, number)
    save(os.path.join(args["--root"], REGISTRY), rows)
    print(proven_line(number, changed))
    return 0


def main(argv: list[str], env: Mapping[str, str]) -> int:
    parsed = _parse(argv)
    if parsed is None:
        print(DOCSTRING.split("usage:")[1], file=sys.stderr)
        return 2
    cmd, args = parsed
    if cmd == "sync":
        return _sync_command(args, env)
    if cmd == "lint":
        return _lint_command(args)
    if cmd not in ("report-only", "prove") or "--workflow-file" not in args:
        print("usage: " + DOCSTRING.split("usage:")[1].split("Exit:")[0].strip(), file=sys.stderr)
        return 2
    try:
        rows = load(os.path.join(args["--root"], REGISTRY))
        jobs = _jobs_of(args)
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as e:
        print(f"gating-checks: cannot read the run's jobs or the registry: {e}", file=sys.stderr)
        return 2
    workflow = os.path.basename(args["--workflow-file"])  # rows name the file, not its path
    if cmd == "prove":
        return _prove_command(rows, workflow, jobs, args)
    only, why = report_only(rows, workflow, jobs)
    print(why)
    return 0 if only else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], ci_machine.environment()))
