#!/usr/bin/env python3
"""How current the local prod mirror (:28017) is, per country, for every tool that reads it (identity-slice --prod-mirror, listing-history, ...)

How current the LOCAL prod mirror (:28017) is, per country -- for every tool that reads it (identity-slice
--prod-mirror, listing-history, ...). Reads only the local mirror, never prod.

  scripts/local-mirror/freshness [cc...] [--max-lag-hours N] [--not-before ISO-8601] [--need coll,coll] [--quiet]
                                 [--generation] [--tail]

  cc               countries (pl de uk es us; default: all five)
  --max-lag-hours  how far behind the wall clock a database may be synced (default 6)
  --not-before     the moment the mirror must not predate: the recording's, which a slice mixes it with
  --need           collections the caller reads: one the mirror holds nothing of is a warning
  --quiet          the per-database line only, not each collection's count and newest write
  --generation     also a `GENERATION <cc> <token>` line a country: the seed generation a reader pins its run to --
                   `seeding` (a seed in flight, or a torn one), `reseed-due` (its state gone, a re-seed next), else the
                   last whole seed's start (`<seconds>.<increment>`), unchanged by tailing -- and a `TAIL <cc> <position>
                   <sync ms>` line, the resume token of the last change tailed (`none` before one) and its cluster
                   time;
  --tail           the `TAIL` line alone (identity-what-if's drain polls it before it fences) identity-what-if fences the
                   tailer for its run and refuses one either is not the same for before, between and after its sides

Prints each database's sync moment (the last change the tailer applied, from its resume token) and lag, then each
mirrored collection's count and newest stamped write. Exit 0 fresh, 3 when any is not (each reason WARNed), 2 when a
country has no mirror database or the mirror Mongo does not answer.
Tests: scripts/local-mirror/freshness_test.py."""
from __future__ import annotations

import datetime
import os
import re
import sys
from dataclasses import dataclass, field
from typing import List, Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from cli import tool_cli, tool_countries  # noqa: E402
from mongo import mongo_local  # noqa: E402
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

TOOL = "freshness"
HERE = os.path.dirname(os.path.abspath(__file__))
USAGE = __doc__ or ""
RULE_SCRIPTS = ("mirror-targets.js", "staleness-rule.js", "freshness-rule.js", "freshness.js")


@dataclass
class Options:
    ccs: List[str] = field(default_factory=list)
    max_lag_hours: str = "6"
    not_before: str = ""
    need: str = ""
    quiet: bool = False
    generation: bool = False
    tail: bool = False


class Unknown(Exception):
    """An argument no flag takes: its line, and the exit 2."""


def read_word(o: Options, argv: List[str], i: int) -> int:
    word = argv[i]
    if word == "--max-lag-hours":
        o.max_lag_hours = tool_cli.value_at(argv, i)
    elif word == "--not-before":
        o.not_before = tool_cli.value_at(argv, i)
    elif word == "--need":
        o.need = tool_cli.value_at(argv, i)
    elif word in ("--quiet", "--generation", "--tail"):
        setattr(o, word[2:], True)
        return i
    elif word.startswith("-"):
        raise Unknown(f"unknown argument {word}")
    else:
        o.ccs.append(word.lower())
        return i
    return i + 1


def not_before_ms(moment: str) -> Optional[int]:
    """`moment` (ISO-8601; a recording's carries nanoseconds, which fromisoformat refuses past six digits) as epoch ms."""
    try:
        text = re.sub(r"(\.\d{6})\d+", r"\1", moment.replace("Z", "+00:00"))
        return int(datetime.datetime.fromisoformat(text).timestamp() * 1000)
    except ValueError:
        return None


def js_list(items: List[str]) -> str:
    return "[" + ",".join(f"'{item}'" for item in items if item) + "]"


def js_flag(value: bool) -> str:
    return "true" if value else "false"


def eval_script(o: Options, uri: str, lag_ms: int, before_ms: Optional[int]) -> str:
    ccs = o.ccs or list(tool_countries.CODES)
    return (f"var LOCAL='{uri}'; var CCS={js_list(ccs)}; var MAX_LAG_MS={lag_ms}; "
            f"var NOT_BEFORE_MS={'null' if before_ms is None else before_ms}; var NEED={js_list(o.need.split(','))}; "
            f"var QUIET={js_flag(o.quiet)}; var GENERATION={js_flag(o.generation)}; var TAIL_ONLY={js_flag(o.tail)}")


def node_options(env: Mapping[str, str]) -> str:
    required = f"--require {HERE}/no-app-registration.js"
    return f"{required} {env['NODE_OPTIONS']}" if env.get("NODE_OPTIONS") else required


def mongosh_command(argv: List[str], env: Mapping[str, str]) -> tool_process.Command:
    return tool_process.Command(argv, {**env, "NODE_OPTIONS": node_options(env)})


def exit_for(status: int, port: str) -> int:
    if status in (0, 2, 3):
        return status
    print(f"[freshness] the local mirror on :{port} did not answer (scripts/local-mirror/start-local-mongo.sh)",
          file=sys.stderr)
    return 2


class Refused(Exception):
    """The options say nothing can be asked: this exit status, its reason already said."""

    def __init__(self, status: int) -> None:
        super().__init__(status)
        self.status = status


def mongosh_argv(o: Options, env: Mapping[str, str]) -> List[str]:
    """The mongosh command line of the check, or Refused for an option that is not what it says."""
    before: Optional[int] = None
    if o.not_before:
        before = not_before_ms(o.not_before)
        if before is None:
            print(f"--not-before: not an ISO-8601 moment: {o.not_before}", file=sys.stderr)
            raise Refused(2)
    try:
        lag_ms = int(float(o.max_lag_hours) * 3600000)
    except ValueError:
        print(f"--max-lag-hours: not a number of hours: {o.max_lag_hours}", file=sys.stderr)
        raise Refused(2)
    uri = mongo_local.local_mongo_uri(env) + "&serverSelectionTimeoutMS=5000"
    argv = ["mongosh", "--nodb", "--quiet", "--eval", eval_script(o, uri, lag_ms, before)]
    for script in RULE_SCRIPTS:
        argv += ["--file", os.path.join(HERE, script)]
    return argv


def run(o: Options, env: Mapping[str, str], runner: tool_process.Runner) -> int:
    try:
        argv = mongosh_argv(o, env)
    except Refused as refused:
        return refused.status
    return exit_for(runner.run(mongosh_command(argv, env)), mongo_local.local_mongo_port(env))


def main(argv: List[str], env: Mapping[str, str], runner: tool_process.Runner) -> int:
    try:
        options = tool_cli.read_options(Options(), argv, USAGE, read_word)
    except Unknown as unknown:
        print(unknown, file=sys.stderr)
        return 2
    except tool_cli.UsageError as error:
        return tool_cli.usage_failed(TOOL, error)
    return 0 if options is None else run(options, env, runner)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_git.shared_runner()))
