#!/usr/bin/env python3
"""Turn a failed SCHEDULED workflow run into a GitHub issue assigned to the repo owner, and close it again when the
workflow next passes.

WHY. A scheduled workflow that fails notifies, at most, whoever last edited its `cron:` line -- by email, if their
settings allow, with nothing anyone tracks. That is how the OG-card generator ran with BLANK proxy credentials and
nobody heard: it now exits non-zero on them, and a red run that reaches nobody is the same silence with a different
colour. An issue assigned to the owner is a notification GitHub always sends (web, mobile, email) and a record that
stays open until the workflow is green again. One issue per workflow: a failure while one is open adds a comment, never
a second issue.

OVERDUE is the same issue for a run that passed but found work past its deadline (a check whose lateness is a task, not
a regression: the owner, 2026-10-27, "CI red should mean only a regression"): it opens or comments the same way, and the
next pass with nothing overdue closes it.

ALERT is the same issue for a run that found a THIRD PARTY's or a BACKLOG's problem -- a vendor down, a quota spent,
untriaged findings piling up -- which no commit of ours made or can mend (ci-failures-2026-10-30, recommendation 2: the
Decodo probe went red 21 times in a row for an outage only the owner could act on). The run stays green; the issue opens
once, its body is REFRESHED (no comment, no new notification) while the condition lasts, and the next clean run closes
it -- the probe that raised it clears it.

A RECOVERED run whose issue GitHub will not let it find or close (its API down past every try) stays green with a
warning: it has nothing to report, and the next pass closes the issue.

The issue is found by its EXACT title: `gh issue list --search` is fuzzy, so an issue that merely mentions the title is
not this one.

Usage (needs GH_TOKEN with `issues: write` and GH_REPO=<owner>/<repo>):
  scheduled-failure-issue.sh failed   "<workflow name>" "<run url>" "<assignee>"
  scheduled-failure-issue.sh overdue  "<workflow name>" "<run url>" "<assignee>"
  scheduled-failure-issue.sh alert    "<workflow name>" "<run url>" "<assignee>" ["<what it found>"]
  scheduled-failure-issue.sh recovered "<workflow name>" "<run url>"

Stdlib only. .github/actions/report-scheduled-run runs it by the name scripts/ci/scheduled-failure-issue.sh; tested by
scheduled_failure_issue_test.py beside it against a fake `gh`."""
from __future__ import annotations

import ci_machine
import json
import subprocess
import sys
from typing import Callable, Dict, List, Optional, Protocol, Sequence

VERDICTS = "failed|overdue|alert|recovered"
REQUIRED = (VERDICTS, "workflow name", "run url")
NOTHING_NAMED = "see the run's warnings"
SIGNED = "Opened by `scripts/ci/scheduled-failure-issue.sh`."


class Failed(Exception):
    """A gh call failed: the tool exits with its status."""

    def __init__(self, code: int) -> None:
        super().__init__(code)
        self.code = code


TRIES = 3
RETRY_SECONDS = "SCHEDULED_ISSUE_RETRY_SECONDS"


def retried(call: Callable[[], "subprocess.CompletedProcess[str]"], tries: int, pause: float,
            sleep: Callable[[float], None]) -> "subprocess.CompletedProcess[str]":
    """`call` until it exits 0, at most `tries` times, `pause` seconds apart; the last answer."""
    done = call()
    for _ in range(tries - 1):
        if done.returncode == 0:
            break
        sleep(pause)
        done = call()
    return done


class GhCalls(Protocol):
    """What a gh call asks of the machine: `LiveGh` answers from it, a unit test's from a table."""

    def run(self, args: Sequence[str], capture: bool) -> "subprocess.CompletedProcess[str]": ...

    def pause(self) -> float: ...

    def sleep(self, seconds: float) -> None: ...


class LiveGh:
    """The gh binary, the environment and sleep (the leaf: each method one effect)."""

    def run(self, args: Sequence[str], capture: bool) -> "subprocess.CompletedProcess[str]":
        sys.stdout.flush()
        return ci_machine.run(["gh", *args], stdout=subprocess.PIPE if capture else None)

    def pause(self) -> float:
        return float(ci_machine.environment().get(RETRY_SECONDS, "10"))

    def sleep(self, seconds: float) -> None:
        ci_machine.sleep(seconds)


LIVE: GhCalls = LiveGh()  # what each report uses unless handed another


def gh(calls: GhCalls, *args: str, capture: bool = False, tries: int = 1) -> str:
    """One gh call, its stdout when `capture`. `tries` above 1: a call that changes nothing twice over (a read, a
    close) is made again, RETRY_SECONDS (10) apart: GitHub's API answers a 502/504 now and then, and one such answer
    must not turn a green scheduled run red (Alert backtest #41)."""
    done = retried(lambda: calls.run(args, capture), tries, calls.pause(), calls.sleep)
    if done.returncode != 0:
        raise Failed(done.returncode)
    return done.stdout or ""


class Report:
    def __init__(self, workflow: str, run_url: str, assignee: str, found: str, calls: GhCalls = LIVE) -> None:
        self.calls = calls
        self.workflow = workflow
        self.run_url = run_url
        self.assignee = assignee
        self.found = found
        self.title = f"Scheduled workflow failing: {workflow}"
        self.open_issue = self.open_issue_titled()

    def open_issue_titled(self) -> Optional[str]:
        """The open issue's number under exactly this title, else None."""
        listed = gh(self.calls, "issue", "list", "--state", "open", "--search", f'"{self.title}" in:title', "--json",
                    "number,title", capture=True, tries=TRIES)
        try:
            issues: List[Dict[str, object]] = json.loads(listed) if listed.strip() else []
        except ValueError:
            raise Failed(5) from None  # what jq's parse error exited with
        return next((str(issue["number"]) for issue in issues if issue.get("title") == self.title), None)

    def create(self, body: str) -> None:
        assignee = ["--assignee", self.assignee] if self.assignee else []
        gh(self.calls, "issue", "create", "--title", self.title, *assignee, "--body", body)

    def comment_or_create(self, comment: str, body: str) -> None:
        if self.open_issue:
            gh(self.calls, "issue", "comment", self.open_issue, "--body", comment)
        else:
            self.create(body)

    def overdue(self) -> None:
        self.comment_or_create(
            f"Still overdue: {self.run_url}",
            f"The scheduled workflow **{self.workflow}** passed, but found work past its deadline: {self.run_url} (its "
            "log's warnings name it). Not a regression, so not a red run.\n\nThis issue stays open until a run finds "
            f"nothing overdue, which closes it. {SIGNED}")

    def alert(self) -> None:
        body = (f"The workflow **{self.workflow}** found a problem that is not a regression of ours (a third party's, "
                f"or a backlog): {self.found or NOTHING_NAMED}.\n\n"
                f"Latest run: {self.run_url} (refreshed while it lasts). The run itself is green: nothing a commit made "
                "or can mend, so no red build and no fixer. This issue closes itself at the next run that finds "
                f"nothing. {SIGNED}")
        if self.open_issue:
            gh(self.calls, "issue", "edit", self.open_issue, "--body", body, tries=TRIES)
        else:
            self.create(body)

    def failed(self) -> None:
        self.comment_or_create(
            f"Failed again: {self.run_url}",
            f"The scheduled workflow **{self.workflow}** failed: {self.run_url}\n\nThis issue stays open until the "
            f"workflow next passes on its schedule, which closes it; further failures are added as comments. {SIGNED}")

    def recovered(self) -> None:
        if self.open_issue:
            gh(self.calls, "issue", "close", self.open_issue, "--comment", f"Passed again: {self.run_url}", tries=TRIES)


ACTIONS: Dict[str, Callable[[Report], None]] = {
    "overdue": Report.overdue, "alert": Report.alert, "failed": Report.failed, "recovered": Report.recovered}


def main(argv: Sequence[str]) -> int:
    for index, what in enumerate(REQUIRED):
        if len(argv) <= index or not argv[index]:
            print(f"scheduled-failure-issue.sh: {index + 1}: {what}", file=sys.stderr)
            return 1
    padded = [*argv, "", ""]
    try:
        report = Report(padded[1], padded[2], padded[3], padded[4])
        action = ACTIONS.get(argv[0])
        if action is None:
            print(f"unknown verdict '{argv[0]}' ({VERDICTS})", file=sys.stderr)
            return 2
        action(report)
    except Failed as failure:
        return outcome_of(argv[0], failure.code)
    return 0


def outcome_of(verdict: str, code: int) -> int:
    """What a gh call failing with `code` makes of the report of `verdict`: a recovered run reports nothing, and the next
    pass closes its issue all the same, so GitHub not answering (Identity CI staleness #114: GraphQL 504s for over a
    minute, past every try) leaves it green with a warning; a failure, an overdue or an alert must reach the owner, so it
    fails."""
    if verdict != "recovered":
        return code
    print("::warning::could not close this workflow's issue: GitHub did not answer; the next passing run closes it")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
