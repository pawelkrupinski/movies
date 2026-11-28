#!/usr/bin/env python3
"""Two "Record scrape fixtures" recordings compared -- "is it the code, or new data?" in seconds.

Per country and venue: listings added, lost and RE-SPELLED (the same listing, its title differing only by whitespace,
case, accents, punctuation or truncation, each named); field shape changes (synopsis, runtime, year, director, cast,
original title, feed ids); venues whose detail pages vanished; origins whose refusal share moved
(scripts/ci/recording_health.py over both enrichment trees); new and gone spellings of known title markers (sneak,
preview, pokaz, double bill, certificates). With --title, each matching listing one by one: "in both, spelled alike,
fields alike" means the input did not move, so a take that moved between the runs moved by the code.

  scripts/recording-diff <runA> <runB> [--country cc]... [--venue S] [--title S] [--limit N] [--corpus-only]

  runA, runB     "Record scrape fixtures" run ids, older first (the report reads A -> B)
  --country      one country or a list (repeatable; --countries a,b alike; default pl de uk us es)
  --venue S      only venues whose name holds S (case and accents aside), each listed listing by listing
  --title S      the listings whose title holds S, one by one (with --venue, at those venues only)
  --limit N      at most N rows a section (default 15)
  --corpus-only  the scrape corpus alone: no enrichment tree is downloaded, origins are not compared

Recordings are the ones scripts/identity-slice reads, downloaded once into $KINOWO_IDENTITY_CACHE (default
~/.cache/kinowo-identity/recordings/<run>/), shared by every worktree; each tree's per-origin manifest is kept beside
them (recording-diff/<run>-<cc>.json), so a second comparison over a run reads no tree again.
The comparison itself is scripts/recording_diff.py. Tests: scripts/recording_diff_cli_test.py."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass, field
from typing import List, MutableMapping, Optional, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from cli import tool_cli, tool_countries  # noqa: E402
from identity_tooling.base.identity_context import Context, Failed  # noqa: E402
from identity_tooling.cache.identity_tools_cache import Tools  # noqa: E402
from processes import machine, tool_python  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

TOOL = "recording-diff"
ENGINE = os.path.join(HERE, "recording_diff.py")


def usage() -> str:
    return (__doc__ or "").split("\nThe comparison itself")[0] + "\n"


@dataclass
class Options:
    runs: List[str] = field(default_factory=lambda: [])
    chosen: List[str] = field(default_factory=lambda: [])
    forwarded: List[str] = field(default_factory=lambda: [])
    corpus_only: bool = False

    def word(self, argv: List[str], i: int) -> int:
        flag = argv[i]
        if flag in ("--venue", "--title", "--limit"):
            self.forwarded += [flag, tool_cli.value_at(argv, i)]
            return i + 1
        if flag.startswith(("--country", "--countries")):
            self.chosen, last = tool_countries.flag_at(argv, i, self.chosen)
            return last
        if flag == "--corpus-only":
            self.corpus_only = True
        elif flag.startswith("-") or len(self.runs) == 2:
            raise tool_cli.Refused(f"unknown argument: {flag}", with_usage=True)
        else:
            self.runs.append(flag)
        return i


def parsed(argv: List[str]) -> Optional[Options]:
    if not argv:
        raise tool_cli.Refused("", with_usage=True)
    o = tool_cli.read_options(Options(), argv, usage(), Options.word)
    if o is None:
        return None
    if len(o.runs) < 2:
        raise tool_cli.Refused("", with_usage=True)
    for run in o.runs:
        if not run.isdigit():
            raise tool_cli.Refused(f"not a run id: {run}")
    return o


class Comparison:
    """One country's comparison: the two recordings in the shared cache, the runs' starts, the engine over them."""

    def __init__(self, ctx: Context, tools: Tools, runner: tool_process.Runner, o: Options) -> None:
        self.ctx, self.tools, self.runner, self.o = ctx, tools, runner, o

    def started(self, run: str) -> str:
        """The run's start (ISO-8601), which tells a response the run recorded from one it restored; kept."""
        path = os.path.join(self.ctx.cache, "recordings", run, "started_at")
        if not self.ctx.files.read_text_or(path, "").strip():
            code, out = self.ctx.gh(self.ctx.gh_read, "api", f"repos/{self.ctx.repository}/actions/runs/{run}",
                                    "--jq", ".run_started_at")
            if code != 0:
                self.ctx.log(f"could not read run {run}'s start (gh failed or timed out): its origins cannot be judged")
                raise Failed(1)
            self.ctx.put(path, lambda handle: bool(handle.write(out.encode())))
        return self.ctx.files.read_text(path).strip()

    def directories(self, cc: str) -> Tuple[str, str, List[str]]:
        run_a, run_b = self.o.runs
        what = "corpus" if self.o.corpus_only else ""
        recordings = self.tools.recordings
        dir_a, dir_b = recordings.recording(run_a, cc, what), recordings.recording(run_b, cc, what)
        since = [] if self.o.corpus_only else ["--since-a", self.started(run_a), "--since-b", self.started(run_b)]
        return dir_a, dir_b, since

    def compare(self, cc: str) -> int:
        """-B: -I ignores PYTHONDONTWRITEBYTECODE, and recording_diff.py imports scripts/ci/recording_health.py, whose
        __pycache__ would land in the checkout (Order independence #103)."""
        try:
            dir_a, dir_b, since = self.directories(cc)
        except Failed:
            self.ctx.log(f"{cc}: not compared (above)")
            return 1
        run_a, run_b = self.o.runs
        argv = tool_python.isolated(ENGINE, cc, dir_a, dir_b, *since, "--label-a", run_a, "--label-b", run_b,
                                    "--health-cache", os.path.join(self.ctx.cache, "recording-diff"), *self.o.forwarded)
        code = self.runner.run(tool_process.Command(argv, self.ctx.env))
        print()
        return 0 if code == 0 else 1


def main(argv: List[str], env: MutableMapping[str, str], runner: tool_process.Runner) -> int:
    code, o = tool_cli.parse_call(TOOL, usage(), lambda: parsed(argv))
    if o is None:
        return code or 0
    ctx = Context.from_environment({**env, "IDENTITY_TOOL": TOOL}, os.path.dirname(HERE))
    comparison = Comparison(ctx, Tools(ctx, sys.stderr), runner, o)
    sys.stdout.flush()
    return max([comparison.compare(cc) for cc in o.chosen or list(tool_countries.CODES)] or [0])


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_git.shared_runner()))
