#!/usr/bin/env python3
"""BACKTEST EVERY ALERT RULE (.github/workflows/alert-backtest.yml, "Backtest every rule"; a `run:` block until 2026-11-28).
Runs infra/bin/backtest-alerts over the restored snapshot with PyYAML's virtualenv first on PATH, its output kept in
$RUNNER_TEMP/backtest.log and shown, copies the two JSON files it rewrote (alert-backtest.json, metric-names.json) to
$RUNNER_TEMP for the artifact, and writes the step summary: the verdict, the log's headline lines and the diff against the
checked-in baseline. The step's status is the backtest's: 0 ok, 1 an alert over budget, 2 the TOOL could not judge (no
snapshot, a snapshot too old for the window, a crash) -- also this script's own unexpected exception, so the two reds
are told apart by the summary's first line and the exit code. After a 2 nothing is copied: the JSON files are the
checked-in ones, and the nightly publish step must not offer them as a result.

  run_alert_backtest.py        env: PATH, RUNNER_TEMP, GITHUB_STEP_SUMMARY"""
from __future__ import annotations

import os
import re
import sys
import traceback
from typing import Callable, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

HEADLINES = re.compile(r"^(backtesting|replay|backtest took|ok$|FAILED|TOOL ERROR|WARNING|  - )")
VERDICTS = {0: "ok", 1: "OVER BUDGET: an alert breaks its budget (exit 1)",
            2: "TOOL ERROR: the backtest could not judge (exit 2), read the log"}
RESULTS = ("infra/test/alert-backtest.json", "infra/test/metric-names.json")


def summary(log_text: str, diff_stat: str, status: int = 0) -> str:
    headlines = [line for line in log_text.splitlines() if HEADLINES.match(line)]
    return "\n".join(["### Alert backtest: " + VERDICTS.get(status, VERDICTS[2]), "```", *headlines, "```", "### Against the checked-in baseline", "```",
                      diff_stat.rstrip("\n"), "```"]) + "\n"


def backtest(env: Mapping[str, str], files: Files, capture: Callable[[Sequence[str]], Tuple[int, str]],
             stream: Callable[[Sequence[str], Callable[[str], None]], int], say: Callable[[str], None]) -> int:
    status, venv_bin = capture(["scripts/python-venv", "scripts/pyyaml-requirements.txt", "yaml"])
    if status != 0:
        error = f"TOOL ERROR -- no python with PyYAML: scripts/python-venv exited {status}, its error is above"
        say(error)
        files.append_text(env["GITHUB_STEP_SUMMARY"], summary(error, "", 2))
        return 2
    lines: List[str] = []

    def shown(line: str) -> None:
        lines.append(line)
        say(line)  # as it comes: a run the timeout cancels leaves its progress in the job log, not nothing
    # PYTHONUNBUFFERED: the tool's stdout is a pipe here, which Python would otherwise hold back in blocks
    status = stream(["env", "PYTHONUNBUFFERED=1", f"PATH={venv_bin.rstrip(chr(10))}:{env['PATH']}", "infra/bin/backtest-alerts",
                     "--source", "snapshot"], shown)
    log = "\n".join(lines) + "\n" if lines else ""
    files.write_text(files.path(env["RUNNER_TEMP"], "backtest.log"), log)
    status = status if status in (0, 1) else 2
    stat = ""
    if status != 2:
        for result in RESULTS:
            files.write_text(files.path(env["RUNNER_TEMP"], os.path.basename(result)), files.read_text(result))
        stat = capture(["git", "diff", "--stat", "--", *RESULTS])[1]
    files.append_text(env["GITHUB_STEP_SUMMARY"], summary(log, stat, status))
    return status


def capture(argv: Sequence[str]) -> Tuple[int, str]:
    """Its status and stdout; its stderr goes to the step's log (kept back, #75's red said nothing but "exit code 2")."""
    done = ci_machine.run(argv, stdout=ci_machine.PIPE)
    return done.returncode, done.stdout


def crash_is_tool_error(run: Callable[[], int]) -> int:
    """`run`'s status; its unexpected exception is the TOOL's error (2), never a verdict (1)."""
    try:
        return run()
    except Exception as err:
        traceback.print_exc()
        print("TOOL ERROR -- %s: %s" % (type(err).__name__, err))
        return 2


def say_now(line: str) -> None:
    """One line of the job log, flushed: stdout is a pipe under Actions, which Python holds back in blocks, so a run the
    timeout cancels would lose its last progress lines."""
    print(line, flush=True)


def main() -> int:
    """The composition root: the environment, the disk and the processes."""
    return crash_is_tool_error(
        lambda: backtest(ci_machine.environment(), Files.here(), capture, ci_machine.stream_lines, say_now))


if __name__ == "__main__":
    sys.exit(main())
