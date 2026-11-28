#!/usr/bin/env python3
"""BACKTEST EVERY ALERT RULE (.github/workflows/alert-backtest.yml, "Backtest every rule"; a `run:` block until 2026-11-28).
Runs infra/bin/backtest-alerts over the restored snapshot with PyYAML's virtualenv first on PATH, its output kept in
$RUNNER_TEMP/backtest.log and shown, copies the two JSON files it rewrote (alert-backtest.json, metric-names.json) to
$RUNNER_TEMP for the artifact, and writes the step summary: the log's headline lines and the diff against the checked-in
baseline. The step's status is the backtest's.

  run_alert_backtest.py        env: PATH, RUNNER_TEMP, GITHUB_STEP_SUMMARY"""
from __future__ import annotations

import os
import re
import sys
from typing import Callable, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

HEADLINES = re.compile(r"^(backtesting|replay|backtest took|ok$|FAILED|  - )")
RESULTS = ("infra/test/alert-backtest.json", "infra/test/metric-names.json")


def summary(log_text: str, diff_stat: str) -> str:
    headlines = [line for line in log_text.splitlines() if HEADLINES.match(line)]
    return "\n".join(["### Alert backtest", "```", *headlines, "```", "### Against the checked-in baseline", "```",
                      diff_stat.rstrip("\n"), "```"]) + "\n"


def backtest(env: Mapping[str, str], files: Files, capture: Callable[[Sequence[str]], Tuple[int, str]],
             stream: Callable[[Sequence[str], Callable[[str], None]], int], say: Callable[[str], None]) -> int:
    status, venv_bin = capture(["scripts/python-venv", "scripts/pyyaml-requirements.txt", "yaml"])
    if status != 0:
        raise SystemExit(status)
    lines: List[str] = []
    status = stream(["env", f"PATH={venv_bin.rstrip(chr(10))}:{env['PATH']}", "infra/bin/backtest-alerts", "--source",
                     "snapshot"], lines.append)
    log = "\n".join(lines) + "\n" if lines else ""
    files.write_text(files.path(env["RUNNER_TEMP"], "backtest.log"), log)
    say(log.rstrip("\n"))
    for result in RESULTS:
        files.write_text(files.path(env["RUNNER_TEMP"], os.path.basename(result)), files.read_text(result))
    stat = capture(["git", "diff", "--stat", "--", *RESULTS])[1]
    files.append_text(env["GITHUB_STEP_SUMMARY"], summary(log, stat))
    return status


def capture(argv: Sequence[str]) -> Tuple[int, str]:
    done = ci_machine.run(argv, capture_output=True)
    return done.returncode, done.stdout


def main() -> int:
    """The composition root: the environment, the disk and the processes."""
    return backtest(ci_machine.environment(), Files.here(), capture, ci_machine.stream_lines, print)


if __name__ == "__main__":
    sys.exit(main())
