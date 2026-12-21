#!/usr/bin/env python3
# Purpose: The pre-push hook's plan modes: which checks, compiles, lints and tests a list of changed paths selects
"""THE PRE-PUSH HOOK'S SELECTION, in Python (scripts/hooks/pre-push hands every plan mode here, and asks its own
questions of it while it runs: the checks a push runs, the test configs it compiles, the lint specs, the unit tests).

  scripts/hooks/pre-push --plan < paths       the checks, one a line, in run order (and every other plan mode the
                                              hook's header lists: --compile-plan, --lint-plan, --unit-plan, ...)
  scripts/pre_push.py <hook> <mode> [args]    what the hook runs: <hook> is its path (its tables lie beside it)
  scripts/pre_push.py <hook> --run [args]     THE RUN: what the hook does for a push (git's stdin) or a dry run
                                              (--range / --checks-only / --fast-only / --verify-only A..B):
                                              scripts/lib/pre_push_hook/pre_push_run.py, the checks the hook's own shell functions
  scripts/pre_push.py <hook> --check <c> <state>   one Python check (scripts/lib/pre_push_hook/checks/pre_push_registry.py) here,
                                              after the run's state (JSON): what the run starts for each

Paths are read on stdin, one a line; the answer goes to stdout. The checkout is the hook's working tree's root (git's);
the hook's tables (lint-registry.tsv, local-tests.txt) and scripts/run-script-tests are read beside the hook, as the
shell hook read them. scripts/hooks/pre_push_test.py holds every mode."""
from __future__ import annotations

import os
import sys
from typing import List, MutableMapping, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from processes import machine  # noqa: E402
from pre_push_hook.plan import pre_push_modes as modes  # noqa: E402
from pre_push_hook.checks import pre_push_check as check_kit  # noqa: E402
from pre_push_hook.checks import pre_push_registry as registry  # noqa: E402
from pre_push_hook import pre_push_run  # noqa: E402
from pre_push_hook.plan.pre_push_repo import Repo, Terminal  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

# git exports these for the repository being pushed; the hook runs at the checkout's root, where git finds it alone
GIT_VARIABLES = pre_push_run.GIT_VARIABLES


def checkout_refusal(mode: str, code: int, root: str, err: str) -> str:
    """Why git found no checkout (its `rev-parse --show-toplevel` exit, root and stderr); "" when it found one."""
    if code == 0 and root:
        return ""
    return no_checkout(mode, code, err)


def no_checkout(mode: str, code: int, err: str) -> str:
    said = err.strip().replace("\n", "; ") or ("it could not be started" if code == 127 else "no answer")
    return f"pre-push {mode}: no checkout: git rev-parse --show-toplevel exited {code} ({said})\n"


def checkout(hook: str, mode: str, env: MutableMapping[str, str]) -> modes.Checkout:
    """The checkout the hook was run in, its root found by git; SystemExit(1) outside one, SAID (agentctl's
    queue reads a plan's nonzero exit as "the hook's plan could not be read" and checks the change again)."""
    for name in GIT_VARIABLES:
        env.pop(name, None)
    code, root, err = machine.both(["git", "rev-parse", "--show-toplevel"], env=env)
    root = root.strip()
    refusal = checkout_refusal(mode, code, root, err)
    if refusal:
        sys.stderr.write(refusal)
        raise SystemExit(1)

    def run(argv: Sequence[str], text: str) -> Tuple[int, str]:
        return machine.output(argv, text, cwd=root, env=env)
    return modes.Checkout(Files(LocalDisk(), root), os.path.dirname(os.path.abspath(hook)), env, run)


def check(hook: str, name: str, state: str) -> int:
    """`--check <name> <state>`: one of the light checks (pre_push_registry), at this directory, after the run's state."""
    env = machine.environment()
    files = Files(LocalDisk(), os.getcwd())
    found = check_kit.Check(Repo(os.getcwd(), env, files), Terminal(sys.stdout, sys.stderr),
                        check_kit.state_of(files.read_text(state)), hook)
    return registry.CHECKS[name](found)


def main(argv: List[str]) -> int:
    if len(argv) == 4 and argv[1] == "--check" and argv[2] in registry.CHECKS:
        return check(argv[0], argv[2], argv[3])
    if len(argv) >= 2 and argv[1] == "--run":
        return pre_push_run.main(argv[0], argv[2:], machine.environment(), sys.stdin, sys.stdout, sys.stderr)
    if len(argv) < 2 or not modes.is_mode(argv[1]):
        sys.stderr.write(__doc__ or "")
        return 64
    hook, mode, args = argv[0], argv[1], argv[2:]
    found = checkout(hook, mode, machine.environment())
    code, out = modes.answer(found, mode, args, "" if mode in ("--unit-universe", "--failure-summary") else sys.stdin.read())
    sys.stdout.write(out)
    return code


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
