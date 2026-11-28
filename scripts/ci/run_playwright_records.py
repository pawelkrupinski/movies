#!/usr/bin/env python3
"""RUN A PAGE-TEST ROW'S PLAYWRIGHT RECORDS (.github/actions/run-page-test, "Run Playwright behaviour specs (blocking)"; a
`run:` block until 2026-11-28). $PW_RUNS holds one record a line, `project ; grep ; grepInvert ; shard` (fields optional,
`;`-separated, trimmed; `project` may be a comma-separated list; a line with no project is skipped). Each record is its own
`npx playwright test` in page-tests-playwright/ with its own junit and html report (PLAYWRIGHT_JUNIT_OUTPUT_NAME,
PLAYWRIGHT_HTML_OUTPUT_DIR: reports/junit-N.xml, reports/html-N) so a second record cannot overwrite the first's results.
Every record runs even when an earlier one failed; the step fails if any did, and a failed record's test-results/ (its
trace and screenshot: a failed test is never rerun) is copied to reports/test-results-N before the next record wipes it.
An empty grepInvert is left off: as an empty regex it would match, and so exclude, every test.

  run_playwright_records.py        env: PW_RUNS, PW_EXTRA (extra flags for every record, e.g. `--repeat-each 5`)"""
from __future__ import annotations

import os
import shlex
import sys
from typing import Callable, List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE]
import ci_machine  # noqa: E402

DIRECTORY = "page-tests-playwright"
Run = Callable[[Sequence[str], Optional[str], Mapping[str, str]], int]  # argv, cwd, extra environment -> status


def records(text: str) -> List[List[str]]:
    """The records with a project: [project, grep, grepInvert, shard], the last field holding any further `;`."""
    parsed = [[field.strip() for field in (line.split(";", 3) + ["", "", ""])[:4]] for line in text.splitlines()]
    return [fields for fields in parsed if fields[0]]


def command(fields: Sequence[str], extra: str) -> List[str]:
    project, grep, grep_invert, shard = fields
    flags = [flag for name in project.split(",") if name.strip() for flag in ("--project", name.strip())]
    for option, value in (("--grep-invert", grep_invert), ("--grep", grep), ("--shard", shard)):
        flags += [option, value] if value else []
    return ["npx", "playwright", "test", *flags, *shlex.split(extra)]


def run_records(env: Mapping[str, str], run: Run, say: Callable[[str], None]) -> int:
    status = 0
    for number, fields in enumerate(records(env.get("PW_RUNS", "")), 1):
        project, grep, grep_invert, shard = fields
        say(f"::group::playwright run {number} — project={project} grep={grep} grep-invert={grep_invert} shard={shard}")
        reports = {"PLAYWRIGHT_JUNIT_OUTPUT_NAME": f"reports/junit-{number}.xml",
                   "PLAYWRIGHT_HTML_OUTPUT_DIR": f"reports/html-{number}"}
        if run(command(fields, env.get("PW_EXTRA", "")), DIRECTORY, reports) != 0:
            status = 1
            run(["cp", "-R", "test-results", f"reports/test-results-{number}"], DIRECTORY, {})
        say("::endgroup::")
    return status


def main() -> int:
    """The composition root: the environment and the processes."""
    return run_records(ci_machine.environment(),
                       lambda argv, cwd, extra: ci_machine.run(argv, cwd=cwd, extra_env=extra).returncode, print)


if __name__ == "__main__":
    sys.exit(main())
