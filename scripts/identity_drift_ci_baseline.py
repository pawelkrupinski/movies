"""identity-drift-ci's baseline and its wait (scripts/identity_drift_ci.py): with --for-red, the rows a red run failed --
their countries, and the red's OWN seed groups pinned, so a row is held against the seeds it failed on --; with --against,
the named run (or main's newest decided one) and its seed groups; the rows the run must judge; and the poll until they have ended."""
from __future__ import annotations

import os
import sys
import time
from typing import Any, Callable, Dict, List, Mapping, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "ci"))
import drift_seeds  # noqa: E402
import identity_drift_ci_runs as runs_  # noqa: E402
from cli import tool_countries  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from identity_drift_ci_runs import Row, say  # noqa: E402
from cli.tool_cli import UsageError  # noqa: E402

ROW_ORDER = ("pl", "de", "uk", "es", "us")  # the rows' order when no country is named


class Unread(Exception):
    """A read the tool cannot judge without: said, exit 2."""


def csv_add(items: List[str], item: str) -> None:
    if item not in items:
        items.append(item)


def expected_rows(countries: List[str], pins: str = "") -> List[str]:
    """`takes-drift (<country>)` for every country: one row each, whatever the pins (drift_seeds.py)."""
    return [f"{drift_seeds.ROW_PHASE} ({tool_countries.name(cc)})" for cc in countries]


def groups_of(rows: List[Row]) -> str:
    """`de:1,uk:2`: the seed group each row replayed, as the run's own steps name it -- a row naming none (a pinned or
    older run) left out, so it replays every group."""
    return drift_seeds.format_groups({tool_countries.code(row.country): row.group for row in rows
                                      if drift_seeds.STEP_GROUP.search(f"(seed group {row.group})")})


class Baseline:
    def __init__(self, reads: runs_.Runs, o: Any) -> None:
        self.reads = reads
        self.o = o
        self.ids: List[str] = []
        self.label = f"run {o.for_red}"

    def resolve(self) -> bool:
        """The baseline set (and the countries and pins it decides); False when a red has nothing to judge (said)."""
        if self.o.for_red and not self.for_red():
            print("DRIFT CLEAN (nothing to judge)")
            return False
        if self.o.against:
            self.against()
        return True

    def jobs(self, run: str) -> List[Row]:
        rows = self.reads.drift_jobs(run)
        if rows is None:
            raise Unread(f"could not read run {run}'s jobs")
        return rows

    def for_red(self) -> bool:
        red = self.o.for_red
        if not red.isdigit():
            raise UsageError(f"--for-red takes a run id or number, not {red}")
        listed = self.reads.listed(["--limit", "300", "--json", "databaseId,number"])
        if listed is None:
            raise Unread(f"could not list {self.reads.workflow}'s runs")
        ids = [str(r["databaseId"]) for r in listed if red in (str(r.get("databaseId")), str(r.get("number")))]
        if not ids:
            say(f"run {red} is no {self.reads.workflow} run among its newest 300: no drift row to judge")
            return False
        red_rows = self.failed_rows(ids)
        if not red_rows:
            say(f"run {red} failed no takes-drift row: nothing for the drift check to judge")
            return False
        self.pin_the_red(red_rows)
        return True

    def failed_rows(self, ids: List[str]) -> List[Row]:
        """The takes-drift rows the runs failed, sorted by name; each run that failed one a baseline."""
        red_rows: Dict[str, Row] = {}
        for run in ids:
            failed = [row for row in self.jobs(run) if row.conclusion == "failure"]
            if failed:
                self.ids.append(run)
            red_rows.update({row.name: row for row in failed if row.name not in red_rows})
        return [red_rows[name] for name in sorted(red_rows)]

    def pin_the_red(self, red_rows: List[Row]) -> None:
        """The red rows' countries, each on the seed group it failed on (its step names it; none -- every group)."""
        self.o.countries = []
        for row in red_rows:
            csv_add(self.o.countries, tool_countries.code(row.country))
        self.o.groups = groups_of(red_rows)
        self.o.pins = self.o.seeds = ""
        say(f"run {self.o.for_red}'s red drift rows: {','.join(row.name for row in red_rows)} -> countries "
            f"{','.join(self.o.countries)}, seed groups {self.o.groups or 'every group'} (the red's own)")
        # what each red row replayed, for a reader that holds the rows to it (agentctl's blame probe: redprobe.py)
        seeds = {row.country: self.reads.artifact_seed(self.ids[0], tool_countries.code(row.country)) for row in red_rows}
        if all(seeds.values()):
            say(f"red seeds {' '.join(f'{country}={seed}' for country, seed in seeds.items())} (the red's own)")

    def against(self) -> None:
        against = self.o.against
        if against == "main":
            self.ids = [self.main_decided()]
        elif against.isdigit():
            self.ids = [against]
        else:
            raise UsageError(f"--against takes a run id or main, not {against}")
        self.label = f"run {self.ids[0]}"
        # the baseline's own seed groups (unless --seeds pinned seeds): the rows replay what it replayed
        if not self.o.pins:
            self.o.groups = groups_of(self.jobs(self.ids[0]))
        say(f"every row held against {self.label} ({against}), on {f'seeds {self.o.pins}' if self.o.pins else 'its seed groups ' + (self.o.groups or 'every group')}")

    def main_decided(self) -> str:
        """main's newest decided run whose drift rows ran (a reused or cancelled run judged none)."""
        listed = self.reads.listed(["--branch", "main", "--limit", "10", "--json", "databaseId,status"]) or []
        for run in [str(r["databaseId"]) for r in listed if r.get("status") == "completed"]:
            rows = self.reads.drift_jobs(run) or []
            if any(row.conclusion in ("success", "failure") for row in rows):
                return run
        raise Unread(f"no decided run of {self.reads.workflow} on main judged its drift rows: nothing to hold this one against")


class Poll:
    """The wait with backoff (IDENTITY_DRIFT_FIRST_WAIT, 60 s, x1.5, at most DISPATCH_BACKOFF_CAP), a line a poll, and
    $KINOWO_PROGRESS_FILE touched, so the pre-push hook's no-progress watchdog sees it alive."""

    def __init__(self, reads: runs_.Runs, run: str, expected: List[str], clock: Callable[[], float], started: float,
                 env: Mapping[str, str], files: Files, sleep: Callable[[float], None] = time.sleep) -> None:
        self.reads, self.run, self.expected, self.clock, self.started, self.env = reads, run, expected, clock, started, env
        self.files = files
        self.sleep = sleep
        self.unread = 0

    def until_ended(self, minutes: int) -> Optional[List[Row]]:
        deadline, delay = self.clock() + minutes * 60, int(self.env.get("IDENTITY_DRIFT_FIRST_WAIT") or 60)
        cap = int(self.env.get("DISPATCH_BACKOFF_CAP") or 300)
        while True:
            now = self.clock()  # read once a pass: the line, the deadline and the minutes all see the same instant
            self.progress()
            rows = self.poll(now)
            if rows is not None:
                return rows
            if now >= deadline:
                # --timeout only stops the WAITING: the run (and its branch, the run's to delete) goes on
                say(f"run {self.run}: the drift rows did not end within --timeout {minutes} minutes -- STILL RUNNING, "
                    "left running (no verdict)")
                say(f"collect it later with  scripts/identity-drift-ci --run {self.run}")
                return None
            self.sleep(delay)
            delay = tool_dispatch.backoff_next(delay, cap)

    def poll(self, now: float) -> Optional[List[Row]]:
        """The rows once every wanted one (or the run) has ended; None while not, or while the run cannot be read --
        ten unreadable reads in a row end the wait."""
        rows = self.reads.drift_jobs(self.run)
        status = self.reads.status(self.run) if rows is not None else None
        if rows is None or status is None:
            self.unread += 1
            if self.unread >= 10:
                raise Unread(f"run {self.run}: ten unreadable reads in a row")
            return None
        self.unread = 0
        return rows if self.said(rows, status, now) or status == "completed" else None

    def said(self, rows: List[Row], status: str, now: float) -> bool:
        """Whether every wanted row has ended, said either way."""
        want = self.expected or [row.name for row in rows if row.name]
        ended = {row.name for row in rows if row.status == "completed"}
        still = sorted(set(want) - ended)
        say(f"run {self.run}: {len(want) - len(still)}/{len(want)} drift row(s) ended, run {status}, "
            f"{int(now - self.started) // 60} min")
        return bool(want) and not still

    def progress(self) -> None:
        path = self.env.get("KINOWO_PROGRESS_FILE")
        if path:
            self.stamp_progress(path)

    def stamp_progress(self, path: str) -> None:
        """The wall clock's second appended to the progress file the caller watches, for a poll that still lives."""
        try:
            self.files.append_text(path, f"{int(machine.wall())}\n")
        except OSError:
            pass
