#!/usr/bin/env python3
"""The changed-paths action's detection (action.yml's `detect` step, a `run:` block until 2026-11-28): did this push
touch a path of the filter set? Writes `changed=true|false` to $GITHUB_OUTPUT.

  env: PATTERNS, BASE, HEAD, EVENT, RUNNER_TEMP, GITHUB_OUTPUT, GITHUB_ACTION_PATH (matches.sh sits there)

Anything that is not a push has no "before" to diff against, nor has the all-zeros `before` of a first push: everything
counts as changed. Otherwise there is NO FAIL-OPEN AND NO FAIL-CLOSED: a missing base commit is fetched treeless
(names are all this diffs) and a fetch or diff that fails fails the job -- failing open would restart the worker on a
transient, failing closed would silently stop deploying a tier (`kinowo-worker-de` once missed deploys for days)."""
from __future__ import annotations

import os
import subprocess
import sys
from typing import Callable, Mapping, Sequence

ZEROS = "0" * 40
Run = Callable[[Sequence[str], str], str]  # argv, stdin -> stdout; a non-zero exit raises


def base_missing(event: str, base: str) -> bool:
    return event != "push" or not base or base == ZEROS


def detect(env: Mapping[str, str], run: Run, say: Callable[[str], None]) -> str:
    """The `changed` output's value; `say` is the step's log."""
    event, base = env.get("EVENT", ""), env.get("BASE", "")
    if base_missing(event, base):
        say(f"no push base to compare against (event={event} base={base or 'unset'}) -- treating everything as changed")
        return "true"
    try:
        run(["git", "cat-file", "-e", f"{base}^{{commit}}"], "")
    except subprocess.CalledProcessError:
        # depth only into a checkout that is already shallow: --depth writes a graft into .git/shallow, which in a full
        # clone shared by worktrees cuts every one of them off from its history (2026-12-14)
        shallow = run(["git", "rev-parse", "--is-shallow-repository"], "").strip() == "true"
        run(["git", "fetch", "--no-tags", *(["--depth=1"] if shallow else []), "--filter=blob:none", "origin", base], "")
    names = run(["git", "diff", "--name-only", base, env["HEAD"]], "")
    say("changed paths:")
    for name in names.splitlines():
        say(f"  {name}")
    patterns = os.path.join(env["RUNNER_TEMP"], "changed-paths-patterns")
    with open(patterns, "w") as handle:
        handle.write(env["PATTERNS"] + "\n")
    changed = run([os.path.join(env["GITHUB_ACTION_PATH"], "matches.sh"), patterns], names).strip()
    say(f"matched the filter set: {changed}")
    return changed


def checked(argv: Sequence[str], stdin: str) -> str:
    return subprocess.run(list(argv), input=stdin, capture_output=False, stdout=subprocess.PIPE, text=True,
                          check=True).stdout


def main() -> int:
    """The composition root: the environment, git and the step's log."""
    changed = detect(os.environ, checked, print)
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        output.write(f"changed={changed}\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
