"""WHAT A RUN SAYS (scripts/run-script-tests): a row a test run -- `<STATUS> <seconds>s  <path>[ (run i/N)][ (floor)]`,
PASS / FAIL / STALLED / TIMEOUT / POLLUTE, sorted by path (agentctl's queuefailure reads them) --, each failure's block
(its failing cases from the whole log, its last 60 lines, where the whole log is kept), STRESS's verdict a test, and
the times each PASS took, merged into $RUN_SCRIPT_TESTS_DURATIONS for the next run's longest-first order."""
from __future__ import annotations

import contextlib
import os
import re
from dataclasses import dataclass, field
from typing import Callable, Dict, List, Optional, Sequence, Tuple

from seams.tool_files import Files
from script_tests.script_tests_pool import TAIL, Result, failing_cases, kept_log

FIELD3 = re.compile(r"^\s*\S+\s+\S+(.*)$")


@dataclass
class Report:
    paths: Sequence[str]
    runs: Sequence[str]
    floor_tests: Sequence[str]
    log_dir: str
    stress: int
    stamp: Callable[[], str]
    files: Files  # where the failing runs' logs are read
    checkout: str = ""  # the checkout's name, in each kept log's file name
    rows: List[str] = field(default_factory=lambda: [])
    failures: List[str] = field(default_factory=lambda: [])
    seconds: Dict[str, int] = field(default_factory=lambda: {})
    failed_paths: List[str] = field(default_factory=lambda: [])
    failed: int = 0

    def add(self, index: int, result: Result, log: str) -> None:
        """A run's row; a failing one's block too, read from its log (which is kept beside the run's logs)."""
        status, path = result.status(), self.paths[index]
        if self.counted(index, result):
            return
        kept = kept_log(self.files, log, self.log_dir, path, self.stamp(), self.checkout)
        self.failures += failure_block(status, path + self.runs[index], result.code, read_lines(self.files, log), kept)

    def counted(self, index: int, result: Result) -> bool:
        """The run's row added: a PASS's time recorded (not under STRESS), a failure counted; whether it passed."""
        status, path = result.status(), self.paths[index]
        floor = " (floor)" if path in self.floor_tests else ""
        self.rows.append("%-7s %4ss  %s%s%s" % (status, result.seconds, path, self.runs[index], floor))
        if status == "PASS":
            if not self.stress:
                self.seconds[path] = result.seconds
            return True
        self.failed += 1
        self.failed_paths.append(path)
        return False

    def pollute(self, path: str, lines: Sequence[str]) -> None:
        """A test that left paths in the checkout: its row says so, and a block names each path."""
        self.failed += 1
        self.failed_paths.append(path)
        for i, row in enumerate(self.rows):
            fields = row.split()
            if len(fields) >= 3 and fields[2] == path:
                self.rows[i] = "POLLUTE" + row[7:] if row.startswith("PASS   ") else row + " (and POLLUTE)"
        self.failures.append(f"\n── POLLUTE {path}: left in the checkout, and made again when it ran alone ──")
        self.failures += ["    " + line for line in lines]
        self.failures.append("    (a test writes only under its own mktemp scratch, and installs its tools outside the "
                             "tree: ~/.cache/kinowo/<tool>/<lock hash>)")

    def passed(self) -> List[str]:
        """The tests whose every run passed (none under STRESS)."""
        return [p for p in self.seconds if p not in self.failed_paths]

    def table(self) -> List[str]:
        """The rows sorted from their third field on (`sort -k3`), then whole."""
        def key(row: str) -> Tuple[bytes, bytes]:
            m = FIELD3.match(row)
            return ((m.group(1) if m else row).encode(), row.encode())
        return sorted(self.rows, key=key)

    def stress_verdicts(self, tests: int) -> List[str]:
        return [f"STRESS  {p}: {self.failed_paths.count(p)} of {self.stress} run(s) failed" for p in self.paths[:tests]]


def failure_block(status: str, run: str, code: int, lines: Sequence[str], kept: Optional[str]) -> List[str]:
    """A failing run's block: its heading, its failing cases from the whole log, the log's last lines, where it is kept."""
    block = [f"\n── {status} {run} (exit {code}) ──", *failing_cases(lines), *("    " + line for line in lines[-TAIL:])]
    return block + ([f"    (whole log: {kept})"] if kept else [])


def read_lines(files: Files, path: str) -> List[str]:
    return files.read_text(path, errors="replace").splitlines()


def read_or_empty(files: Files, path: str) -> str:
    try:
        return files.read_text(path)
    except OSError:
        return ""


def parsed_times(text: str) -> Dict[str, int]:
    """The durations cache's rows, `<path>\t<seconds>`; a row with no whole seconds left out."""
    rows = (line.partition("\t") for line in text.splitlines())
    return {path: int(secs) for path, _, secs in rows if secs.isdigit()}


def recorded(files: Files, durations: str) -> Dict[str, int]:
    return parsed_times(read_or_empty(files, durations))


def longest_first(files: Files, root: str, paths: Sequence[str], durations: str) -> List[str]:
    """The slowest (by its last PASS) first; one with no record before them all, the larger file first."""
    secs = recorded(files, durations)

    def key(path: str) -> Tuple[int, int, bytes]:
        if path in secs:
            return (1, -secs[path], path.encode())
        return (0, -files.size(os.path.join(root, path)), path.encode())
    return sorted(paths, key=key)


def merged_times(cached: str, seconds: Dict[str, int]) -> str:
    """The cache's text with this run's times: theirs replace a row's, the other rows stay after them."""
    rows = [f"{p}\t{s}" for p, s in seconds.items()]
    rows += [line for line in cached.splitlines() if line.partition("\t")[0] not in seconds]
    return "".join(row + "\n" for row in rows)


def keep_times(files: Files, durations: str, seconds: Dict[str, int]) -> None:
    """This run's times kept (none: the cache untouched): written aside and renamed in; a failing write is no error."""
    if seconds:
        with contextlib.suppress(OSError):
            files.replace_text(durations, merged_times(read_or_empty(files, durations), seconds))


def floor_block(findings: Sequence[str], bash: str) -> List[str]:
    """The floor's findings (they fail the run whatever its tests say): said, none when there are none."""
    if not findings:
        return []
    return ["", *findings, f"run-script-tests: {len(findings)} thing(s) the floor bash {bash} cannot run (FLOOR)"]


def heavy_hint(heavy: Sequence[str]) -> str:
    names = "".join(" " + h for h in heavy)
    return (f"run-script-tests: concurrency-heavy, selected:{names} -- `scripts/run-script-tests --stress 4{names}` "
            "(PREPUSH_STRESS=4 at a push) runs each 4 times at once under CPU load (STRESS)")
