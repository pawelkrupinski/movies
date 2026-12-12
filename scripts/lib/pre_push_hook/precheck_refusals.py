"""WHAT A PRECHECK REFUSAL SAYS (scripts/land_precheck.py): pure functions from a step's log to the lines that name what
failed, so a refusal names its spec or test, its ratchet entries (the kind and the key) or its file -- never the hook's
chatter. agentctl's NOT LANDED line quotes a refused step's FIRST two lines that are not noise (hookoutput.precheck_reason):
2026-12-03..09 those were `pre-push --checks-only: the red gate is not judged` and a frozen-rows WARN, and the entry that
failed sat 15 lines below. So the entries come first, one line each, and the chatter and the passing rows are dropped.

A ratchet's refusal is an upper-case heading (`COMPLEXITY GREW past <baseline>:`, `MIXED FELL BELOW <baseline>, UNRECORDED
(2 rows): ...`) over `- <key> <value>` lines: each becomes `<heading>: <key> <value>`. An sbt log's refusal is its failing
specs and tests (`failing specs: a.ASpec, b.BSpec`, the `*** FAILED ***` lines with their message) and its errors. A script
self-test's is the rows of run-script-tests' table (`FAIL 3s scripts/x-test.sh`, the shape agentctl reads)."""
from __future__ import annotations

import re
from typing import List, Sequence

ANSI = re.compile(r"\x1b\[[0-9;]*m")
DETAIL_LINES = 40
CLUE_LINES = 20
FALLBACK_LINES = 3
# `COMPLEXITY GREW past x:`, `PYTHON QUALITY PAST A LIMIT where ...`, `THE FALL LOCK ...`: two upper-case words to start
HEADING = re.compile(r"^(?:[A-Z]{2,}(?: [A-Z]{2,})+)\b")
ITEM = re.compile(r"^- (.+)$")
HEADING_ITEMS = 6
# the hook's own chatter and the rows saying a ratchet held: never the reason
CHATTER = re.compile(r"^(?:▸ pre-push|! pre-push|WARN frozen-rows|blocked by:)|^\W*$")
PASSING = re.compile(r": within |exemptions: \d+ rows|: no two names|: \d+ declared, every one")
FAILED_CHECK = re.compile(r"^! pre-push (\S+) FAILED")
CLUE_LINE = re.compile(r"^\[info\]   +[^ ]")
STACK_FRAME = re.compile(r"^\[info\] +at ")
FAILED_TEST = re.compile(r"\*\*\* FAILED")
FAILED_SUMMARY = re.compile(r"Failed tests:|\[error\]")
FAILED_SPEC = re.compile(r"^\[error\]\s+((?:[a-z_]\w*\.)+[A-Z]\w*)\s*$")
SCRIPT_TEST_ROW = re.compile(r"^\s*(?:FAIL|POLLUTE|STALLED|TIMEOUT)\s+\d+s\s+\S+")
# where a changed path makes the self-tests of its tool worth running before the queue (CLAUDE.md: scripts/,
# .github/scripts/, .github/actions/ and the mobile scripts)
SCRIPT_ROOTS = ("scripts/", ".github/scripts/", ".github/actions/", "android/scripts/", "ios/scripts/")


def plain(text: str) -> str:
    return ANSI.sub("", text)


def touches_script_roots(names: str) -> bool:
    """Whether a changed path (a line of `names`) lies under a script-test root."""
    return any(line.startswith(SCRIPT_ROOTS) for line in names.splitlines())


SPEC_OR_REGISTRY = re.compile(r"(/src/test/scala/.*Spec\.scala|^scripts/hooks/lint-registry(\.tsv|-missing)|^scripts/ci/lint_registry_reads\.py)$")


def touches_specs_or_registry(names: str) -> bool:
    """Whether a changed path (a line of `names`) is a Scala spec or the lint registry's own table or readers: the
    paths a rowless repo-reading spec can come from."""
    return any(SPEC_OR_REGISTRY.search(line) for line in names.splitlines())


def unregistered_detail(missing: str) -> str:
    """What `scripts/hooks/lint-registry-missing` printed (`<module>:<package.Spec>`, a line each) as refusal lines, each in
    the scalatest shape agentctl names a failing test by (`- <name> *** FAILED ***`); "" when it printed none."""
    return "".join(f"- {spec} has no lint-registry row: add one to scripts/hooks/lint-registry.tsv (its header has the "
                   f"format) *** FAILED ***\n" for spec in missing.split())


def registry_verdict(code: int, text: str) -> "tuple[str, str]":
    """The registry step's (status, detail): FAIL naming each rowless spec, UNCHECKED when the check itself failed, else PASS."""
    detail = unregistered_detail(text)
    return ("UNCHECKED", "") if code != 0 else ("FAIL", detail) if detail else ("PASS", "")


def selected_tests(listing: str) -> int:
    """How many self-tests a `run-script-tests --list` answer names (a line each: path, tag, reason)."""
    return sum(1 for line in listing.splitlines() if line.strip())


def ratchet_refusals(lines: Sequence[str]) -> List[str]:
    """One line a refused ratchet entry, `<heading>: <entry>`, the heading alone when it lists none; [] when no
    heading is there."""
    out: List[str] = []
    heading = ""
    items = 0
    for raw in lines:
        line = raw.strip()
        item = ITEM.match(line)
        if HEADING.match(line):
            heading, items = line.rstrip(":"), 0
            out.append(heading)
        elif item and heading and items < HEADING_ITEMS:
            items += 1
            if items == 1:
                out.pop()  # the heading alone said nothing: its entries say it
            out.append(f"{heading}: {item.group(1)}")
        elif not item:
            heading = ""
    return out


class FailureLines:
    """The failure's own lines of an sbt log: each failing test with its whole assertion message (the indented lines
    under it, up to its first stack frame, at most CLUE_LINES), the failed suites, sbt's errors -- never the specs that
    passed (2026-11-19: every passing `should` line was kept, the assertion dropped, and the NOT LANDED named two
    passes; 2026-11-23, b4be01: only the message's first line was kept, and a withClue's reason list under it was
    lost)."""

    def __init__(self) -> None:
        self.kept: List[str] = []
        self.specs: List[str] = []
        self.clue = 0  # 0: not inside a failing test's message, else the lines of it kept so far, plus one

    def in_clue(self, line: str) -> bool:
        """`line` read as a line of the message of the failing test above it (kept while room is left)."""
        if not (self.clue and CLUE_LINE.search(line) and not STACK_FRAME.search(line)):
            self.clue = 0
            return False
        if self.clue <= CLUE_LINES:
            self.kept.append(line)
        self.clue += 1
        return True

    def feed(self, line: str) -> None:
        if self.in_clue(line):
            return
        spec = FAILED_SPEC.match(line.strip())
        if spec:
            self.specs.append(spec.group(1))  # said once, on the `failing specs:` line
        elif FAILED_TEST.search(line):
            self.kept.append(line)
            self.clue = 1
        elif FAILED_SUMMARY.search(line):
            self.kept.append(line)

    def lines(self) -> List[str]:
        """The failed specs named on one line first, then everything kept."""
        named = [f"failing specs: {', '.join(sorted(set(self.specs)))}"] if self.specs else []
        return named + self.kept


def sbt_failures(log: str) -> List[str]:
    """The lines of `log` that say why sbt failed; none when it names no failure."""
    failure = FailureLines()
    for line in log.splitlines():
        failure.feed(line)
    return failure.lines()


def failure_lines(log: str) -> str:
    """The lines of `log` that say why it failed; the log whole when none of them is in it."""
    lines = sbt_failures(log)
    return "\n".join(lines) + "\n" if lines else log


def refusal_detail(text: str) -> str:
    """What a refused hook or sbt step says: its ratchet entries when it has any, else its failing specs and tests, else
    its lines less the hook's chatter and the rows that passed; the last DETAIL_LINES at most (the first of them are the
    reason)."""
    text = plain(text)
    entries = ratchet_refusals(text.splitlines())
    # an entry says why it failed even when its reason reads like a passing row (`...: within its rule now: strike its
    # exemption`): only the chatter filter applies to it, the passing-row filter to the leftover lines alone
    refused = [line for line in entries + sbt_failures(text) if not CHATTER.search(line.strip())]
    if not refused:
        refused = [line for line in text.splitlines() if not (CHATTER.search(line.strip()) or PASSING.search(line))]
    if not refused:  # a reason is never empty: the log's own last lines
        refused = [line for line in text.splitlines() if line.strip()][-FALLBACK_LINES:]
    return "\n".join(failed_checks(text) + refused[:DETAIL_LINES]) + "\n"


def failed_checks(text: str) -> List[str]:
    """`failed checks: designrules, catalogue` from the hook's `! pre-push <check> FAILED` markers, in order; [] when
    the log has none -- so the refusal names the check that refused, which agentctl shows as the reason's first line."""
    names = [m.group(1) for m in map(FAILED_CHECK.match, (line.strip() for line in text.splitlines())) if m]
    return [f"failed checks: {', '.join(dict.fromkeys(names))}"] if names else []


def wide_selection(code: int, listing: str, cap: int) -> str:
    """Why a change's self-tests are left to the landing check: the count of the `--list` answer past `cap`; "" when
    they run (a list that failed says nothing about the count, the run then reports its own failure)."""
    count = selected_tests(listing)
    return f"{count} self-tests selected, past {cap}: left to the landing check" if code == 0 and count > cap else ""


def script_test_detail(verdict: str, text: str) -> str:
    """A self-test run's detail: only a FAIL is read for its table's failing rows (`FAIL 3s scripts/x-test.sh`) first,
    then the rest of the output; a bound's end keeps the run's text."""
    if verdict != "FAIL":
        return text
    lines = plain(text).splitlines()
    rows = [line.strip() for line in lines if SCRIPT_TEST_ROW.match(line)]
    rest = [line for line in lines if not SCRIPT_TEST_ROW.match(line) and not CHATTER.search(line.strip())]
    return "\n".join(rows + rest[-DETAIL_LINES:]) + "\n"
