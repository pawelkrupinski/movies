#!/usr/bin/env python3
"""THE GOVERNED FAN-OUT FOR A SHELL (the owner, 2026-11-25: "fix structurally" -- load 103 on 18 cores while `agentctl
gov status` said 0 admitted: the mutation tests' `xargs -P 4`, run beside eight others by run-script-tests, held no
ticket). `xargs -P N` with its width from the governor (scripts/lib/governor/jvm_gate.py's JvmGate.width):

  scripts/gov-parallel --job J -P N [xargs options...] [command...]

  --job J   what the ticket is charged as (mutation-tests, ...)
  -P N      the width it wants

Under a ticket already ($AGENTCTL_GOV_WIDTH: a check's hook, run-script-tests' test, a gov-run with cores) it takes
none and runs at most that wide -- a nested fan-out never waits on its own parent; else it waits for a ticket charged
N cores, held on descriptor 7 by xargs and every command it starts, given back when they have all ended. Each command
runs with AGENTCTL_GOV_WIDTH=1: one core of it, so a fan-out inside runs one wide. No governor (Linux CI,
KINOWO_GOVERNOR=0): N wide. scripts/ci/fanout_lint.py refuses an `xargs -P` anywhere else.
Exit: xargs's; 64 usage. Tests: scripts/gov-parallel-test.sh."""
from __future__ import annotations

import os
import sys
from typing import List, MutableMapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from gate_run import compose_gate, exec_command, run_child  # noqa: E402
from processes import machine  # noqa: E402

TOOL = "gov-parallel"
EX_USAGE = 64


def usage() -> str:
    body = (__doc__ or "").split("\n\n", 1)[1].split("\nUnder a ticket already")[0]
    return body.strip("\n") + "\n"


def parse(argv: Sequence[str]) -> Optional[Tuple[str, int, List[str]]]:
    """(the job, the width wanted, xargs's own arguments); None when the line is not a call."""
    job, want, i = "", "", 0
    while i < len(argv):
        if argv[i] == "--job" and i + 1 < len(argv):
            job, i = argv[i + 1], i + 2
        elif argv[i] == "-P" and i + 1 < len(argv):
            want, i = argv[i + 1], i + 2
        elif argv[i] in ("-h", "--help"):
            return None
        else:
            break
    return (job, int(want), list(argv[i:])) if job and want.isdigit() else None


def main(argv: Sequence[str], env: MutableMapping[str, str]) -> int:
    call = parse(argv)
    if call is None:
        print(usage(), end="", file=sys.stderr)
        return EX_USAGE
    job, want, rest = call
    gate = compose_gate(env)
    width = gate.width(job, job, want, "1")
    env["AGENTCTL_GOV_WIDTH"] = "1"
    command = ["xargs", "-P", str(width), *rest]
    if not gate.slot:
        return exec_command(TOOL, command)
    try:
        return run_child(TOOL, command)
    finally:
        gate.release()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
