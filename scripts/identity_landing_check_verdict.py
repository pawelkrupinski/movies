"""THE VERDICT of scripts/identity-landing-check (identity_landing_check.py), last on stdout, from what the measure, the
drift group and each spec group left under the change's out directory: `LANDABLE` (0), `BLOCKED` with each failing spec,
its test and a hint for its usual cause (1), or `NO VERDICT` when a group or the measure could not run (2).

The blocked rows are "<what><TAB><test><TAB><hint>" lines, each read back as the shell tool's `IFS=$'\\t' read -r` read
it (`read_fields`): a run of tabs is one separator, and the last field takes the rest."""
from __future__ import annotations

import os
import re
from typing import Callable, List, NamedTuple, Optional, cast

import identity_landing_check_sbt as sbt
from seams.tool_files import Files

NOT_LANDABLE_HINT = ("a take moved wrong or a right one was lost: the measure's table, {out}/measure.txt "
                     "(scripts/identity-slice --explain its listings)")
DRIFT_HINT = ("the incremental state ends elsewhere than a whole resolve, or a take flips on the way: each row's "
              "verdict and report lines in {out}/drift.txt; a fix, never an allow-list entry (a list takes rows only "
              "at its check's birth: scripts/ci/commit_rules.py)")


def group_outcome(rc: str, found: List[str]) -> str:
    """A spec group's outcome from its exit text and its failing specs: `passed`, `could-not-run` or `failed`."""
    if rc == "0" and not found:
        return "passed"
    if rc == "2" and not found:
        return "could-not-run"
    return "failed"


def lines(files: Files, path: str) -> List[str]:
    """The file's lines as sed and grep read them ([] when it is missing)."""
    try:
        text = files.read_text(path, errors="replace")
    except OSError:
        return []
    split = text.split("\n")
    return split[:-1] if split and split[-1] == "" else split


def last_line(files: Files, path: str) -> str:
    """`tail -1`."""
    found = lines(files, path)
    return found[-1] if found else ""


def why_not(files: Files, log: str, tool: str) -> str:
    """": <the tool's last word on why it stopped>" (e.g. identity-ci-run's "could not push measure/…: remote rejected
    (unable to migrate objects to permanent storage)"), or "" when the log has none."""
    said = [line for line in lines(files, log) if line.startswith(f"{tool}: ")]
    return f": {said[-1][len(tool) + 2:]}" if said else ""


def read_fields(line: str, count: int) -> List[str]:
    """`IFS=$'\\t' read -r a b c`: leading and trailing tabs dropped, a run of tabs one separator, the last field the
    rest of the line."""
    rest, fields = line.strip("\t"), cast(List[str], [])
    while len(fields) < count - 1 and rest:
        head, _, rest = rest.partition("\t")
        fields.append(head)
        rest = rest.lstrip("\t")
    fields.append(rest)
    return fields + [""] * (count - len(fields))


def measure_reasons(text: List[str]) -> str:
    """The three lines after the measure's NOT LANDABLE, their "- " dropped, joined by ';'."""
    start = next((i for i, line in enumerate(text) if line.startswith("NOT LANDABLE")), None)
    if start is None:
        return ""
    return ";".join(re.sub(r"^ *- ", "", line, count=1) for line in text[start + 1:start + 4])


class Report(NamedTuple):
    """What one check adds to the verdict: its line, the `blocked` rows it owes and the names it could not check."""
    line: str
    blocked: List[str]
    unknown: List[str]


def group_report(name: str, outcome: str, folder: str, found: List[str], why: Callable[[str], str]) -> Report:
    """A spec group's line and what it owes; `why` reads a log's last word, asked (of the group's ci-run log) only when
    it could not run."""
    if outcome == "passed":
        return Report(f"  {name:<11} passed", [], [])
    if outcome == "could-not-run":
        return Report(f"  {name:<11} could not run{why(os.path.join(folder, 'ci-run.log'))} ({folder}/)", [], [name])
    rows = [f"{spec}\t{test}\t{sbt.hint(spec, test, detail)}" for spec, test, detail
            in (read_fields(line, 3) for line in found or [f"{name}\t(sbt failed, no test named)"])]
    return Report(f"  {name:<11} FAILED ({os.path.join(folder, 'sbt.log')})", rows, [])


def drift_report(rc: int, said: str, out: str, why: Callable[[str], str]) -> Report:
    """The drift check's line and what it owes; `why` reads a log's last word, asked (of the check's log) only when it
    could not check."""
    if rc in (0, 1):
        return Report(f"  drift       {said}", [f"drift\t{said}\t" + DRIFT_HINT.format(out=out)] if rc == 1 else [], [])
    log = os.path.join(out, "drift.log")
    return Report(f"  drift       could not check{why(log)} ({log})", [], ["drift"])


class Verdict:
    def __init__(self, commit: str, base: str, out: str, files: Files) -> None:
        self.commit, self.base, self.out, self.files = commit, base, out, files
        self.blocked: List[str] = []
        self.unknown: List[str] = []

    def of(self, measure_rc: Optional[int], drift_rc: Optional[int], groups: Optional[List[str]]) -> int:
        """Every check's line, then the verdict; its exit. None: not run."""
        print(f"identity landing check: {self.commit[:12]} over {self.base[:12]}")
        if measure_rc is not None:
            self.measure(measure_rc)
        if drift_rc is not None:
            self.drift(drift_rc)
        for name in groups or []:
            self.group(name)
        print()
        return self.final()

    def measure(self, rc: int) -> None:
        text = lines(self.files, os.path.join(self.out, "measure.txt"))
        log = os.path.join(self.out, "measure.log")
        if rc == 0:
            said = next((line for line in text if re.match(r"(LANDABLE|NOT LANDABLE)", line)), "")
            print(f"  measure     {said or 'LANDABLE'}")
        elif rc == 1:
            print("  measure     NOT LANDABLE")
            self.blocked.append(f"measure\tNOT LANDABLE: {measure_reasons(text)}\t"
                                + NOT_LANDABLE_HINT.format(out=self.out))
        elif rc == 3 and "STILL RUNNING" in "\n".join(lines(self.files, log)):
            print(f"  measure     still running at --timeout, left running: collect with identity-measure --run <id> "
                  f"({log})")
            self.unknown.append("measure")
        elif rc == 3:
            print("  measure     not answered by the footprint (--footprint-only)")
            self.blocked.append("measure\t--footprint-only could not answer\trun without --footprint-only for the full "
                                "measure")
        else:
            print(f"  measure     could not measure{why_not(self.files, log, 'identity-measure')} ({log})")
            self.unknown.append("measure")

    def drift(self, rc: int) -> None:
        said = last_line(self.files, os.path.join(self.out, "drift.txt"))
        self.add(drift_report(rc, said, self.out, lambda log: why_not(self.files, log, "identity-drift-ci")))

    def group(self, name: str) -> None:
        folder = os.path.join(self.out, name)
        exit_file = os.path.join(folder, "exit")
        rc = "\n".join(lines(self.files, exit_file)).rstrip("\n") if self.files.is_file(exit_file) else "2"  # `$(cat exit || echo 2)`
        log = os.path.join(folder, "sbt.log")
        found = sbt.failures(self.files, log) if self.files.is_file(log) else []
        self.add(group_report(name, group_outcome(rc, found), folder, found, lambda log: why_not(self.files, log, "identity-ci-run")))

    def add(self, report: Report) -> None:
        print(report.line)
        self.blocked += report.blocked
        self.unknown += report.unknown

    def final(self) -> int:
        if self.blocked:
            print("BLOCKED")
            for row in self.blocked:
                spec, test, why = read_fields(row, 3)
                print(f"  - {spec}: {test}")
                print(f"    hint: {why}")
            if self.unknown:
                print(f"  (and could not check: {' '.join(self.unknown)})")
            return 1
        if self.unknown:
            print(f"NO VERDICT: could not check {' '.join(self.unknown)} -- see {self.out}")
            return 2
        print("LANDABLE")
        return 0
