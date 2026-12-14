#!/usr/bin/env python3
"""DECIDE WHETHER THE LANDING CHECK'S BUILD CACHE NEEDS BUILDING (.github/workflows/precheck-build-cache.yml, plan job,
the `decide` step; a `run:` block until 2026-11-28). Prints `changed=true|false` to $GITHUB_OUTPUT: true for anything but a
workflow_run (a dispatch asks for a build), with no earlier successful run of this workflow, or when that run's commit is
unreachable; otherwise whether a path changed since it matches PATTERNS (.github/actions/changed-paths/matches.sh).

  plan_precheck_build.py        env: EVENT, PATTERNS, GITHUB_REPOSITORY, GITHUB_OUTPUT, RUNNER_TEMP (+ GH_TOKEN)"""
from __future__ import annotations

import os
import sys
from typing import Callable, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

MATCHES = os.path.join(os.path.dirname(os.path.dirname(HERE)), ".github/actions/changed-paths/matches.sh")
Run = Callable[[Sequence[str], str], Tuple[int, str]]  # argv, stdin -> (exit status, stdout)


def required(run: Run, argv: Sequence[str], stdin: str) -> str:
    """A command's stdout; the step fails (as under `set -e`) when it does."""
    status, out = run(argv, stdin)
    if status != 0:
        raise SystemExit(f"{argv[0]} failed with status {status}")
    return out


def fetched(run: Run, base: str) -> bool:
    """Whether `base` was fetched, treeless, and `--depth=1` only into a checkout that is already shallow: the flag
    writes a graft into .git/shallow, which in a full clone shared by worktrees cuts each of them off from its history
    (2026-12-14)."""
    shallow = run(["git", "rev-parse", "--is-shallow-repository"], "")[1].strip() == "true"
    return run(["git", "fetch", "--no-tags", *(["--depth=1"] if shallow else []), "--filter=blob:none", "origin", base],
               "")[0] == 0


def decide(env: Mapping[str, str], run: Run, files: Files, say: Callable[[str], None]) -> str:
    """`true` or `false`: whether sbt's inputs moved since the newest successful run's commit."""
    if env["EVENT"] != "workflow_run":
        say(f"{env['EVENT']}: a build was asked for")
        return "true"
    base = required(run, ["gh", "run", "list", "--repo", env["GITHUB_REPOSITORY"], "--workflow",
                          "precheck-build-cache.yml", "--branch", "main", "--status", "success", "--limit", "1",
                          "--json", "headSha", "--jq", '.[0].headSha // ""'], "").strip()
    if not base:
        say("no earlier successful run: building")
        return "true"
    reachable = run(["git", "cat-file", "-e", f"{base}^{{commit}}"], "")[0] == 0 or fetched(run, base)
    if not reachable:
        say(f"base {base} unreachable: building")
        return "true"
    patterns = files.path(env["RUNNER_TEMP"], "precheck-patterns")
    files.write_text(patterns, env["PATTERNS"].rstrip("\n") + "\n")
    changed = required(run, ["git", "diff", "--name-only", base, "HEAD"], "")
    say(f"changed since {base}:")
    for line in changed.splitlines():
        say(f"  {line}")
    verdict = required(run, [MATCHES, patterns], changed).strip()
    say(f"sbt's inputs changed: {verdict}")
    return verdict


def process(argv: Sequence[str], stdin: str) -> Tuple[int, str]:
    done = ci_machine.run(argv, capture_output=True, input_text=stdin)
    return done.returncode, done.stdout


def main() -> int:
    """The composition root: the environment, gh / git / matches.sh and the files."""
    env, files = ci_machine.environment(), Files.here()
    verdict = decide(env, process, files, print)
    files.append_text(env["GITHUB_OUTPUT"], f"changed={verdict}\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
