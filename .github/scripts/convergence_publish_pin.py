"""THE PIN GUARD (convergence_publish.py `verified-pin`): a country is pinned only on proof. A verify that did not
succeed, diagnostics that do not show the served-corpus check ran, any finding in them, no pinned copy of the
recording's tree, or a corpus that could not be archived is a refusal, and that country's pair stays as it was.

A PINNED PAIR OUTLIVES ITS ARTIFACT: the corpus half is the recording run's scrape-fixtures-<code> artifact, kept 14
days, while the pin names it for weeks (Identity takes #76, run 43317254260). So the pin archives the corpus itself as
scrapes-<code>-<run>.tar.gz on the permanent RECORDING_ARCHIVE_TAG release (default identity-recordings), where
convergence-setup, convergence-preflight.sh and identity-fetch-recording.sh read it once the artifact is gone.

ONE DEADLINE, VERIFIED_PIN_SECONDS (default 1200) from the start, kept under the pin step's `timeout-minutes`: each
corpus download gets what is left of it (600 s at most), and a country with none left is refused.

THE REPLACED PAIR STAYS ONE MOVE: a leg replays the pair it was planned on, hours before it may run (Identity drift
explorer #94: the germany leg planned at 20:56Z restored at 04:12Z, a minute after the pin moved de off 49180713205 and
the prune took that pair, sixth newest, with its fills). So a move writes the run it left as the marker's second line,
`<old run> replaced by <new run>`, which the prune keeps (every line's run) until the next move; readers take line one.

THE MOVE LOG: every country whose pin moves to another run appends `<UTC time> <code> <old run> <new run>` (tab-separated,
`none` for a first pin) to the release's pin-moves.tsv, AFTER its marker: the pin stands even if the log could not be
written (a warning). Identity takes' summary and `scripts/ci/identity_ci_staleness.py` (a pin older than 10 days) point
at it, so a takes shift right after a move is read against the move."""
from __future__ import annotations

import datetime
import os
import re
import sys
import time
from typing import Callable, List, Mapping, Optional, Protocol, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts/lib"))
import convergence_release  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

DOWNLOAD_MOST = 600
MOVES = "pin-moves.tsv"


class Releases(Protocol):
    """What a pin needs of convergence_publish.py's Publish: the release, its writes and its pruning."""
    env: Mapping[str, str]
    runner: tool_process.Runner
    github: convergence_release.GitHub
    files: Files

    def tag(self) -> str: ...

    def say(self, line: str) -> None: ...

    def release(self, *args: str) -> int: ...

    def asset_names(self, quiet: bool = False) -> Optional[List[str]]: ...

    def prune_pairs(self, code: str) -> None: ...


class Refused(Exception):
    """This country is not pinned; the message says why (an `::error::` line)."""


class Pin:
    def __init__(self, publish: Releases, run: str, verdict: str, directory: str,
                 now: Callable[[], float] = time.time) -> None:
        self.publish = publish
        self.run = run
        self.verdict = verdict
        self.directory = directory
        self.now = now
        self.seconds = publish.env.get("VERIFIED_PIN_SECONDS") or "1200"
        self.deadline = now() + int(self.seconds)
        self.names: List[str] = []

    def countries(self, countries: str) -> int:
        tag = self.publish.tag()
        names = self.publish.asset_names()
        if names is None:
            self.publish.say(f"::error::could not list release {tag} -- no pair pinned")
            return 1
        self.names = names
        refused = 0
        for code in countries.replace(",", " ").split():
            try:
                self.country(code)
            except Refused as e:
                if str(e):
                    self.publish.say(f"::error::{code}: {e} -- {code}'s pair stays as it was")
                refused = 1
            except convergence_release.Exit:
                refused = 1
        return refused

    def country(self, code: str) -> None:
        if self.verdict != "success":
            raise Refused(f"recording {self.run}'s verify ended {self.verdict}, not success")
        self.no_finding(code)
        tree = pinned_tree(self.names, code, self.run)
        if not tree:
            raise Refused(f"no pinned copy enrichment-{code}-{self.run}.tar.* of recording {self.run} on "
                          f"{self.publish.tag()}")
        self.archive_corpus(code)
        marker = f"hermetic-{code}.txt"
        previous = self.marker_text(marker)
        before = pinned_run(previous)
        self.put(marker, marker_text(f"{self.run} {self.recorded(code) or 'unknown'} {tree}", previous))
        self.publish.say(f"pinned recording {self.run} ({tree}) as {code}'s hermetic pair: its verify on main's code was"
                         " green with no finding")
        if before != self.run:
            self.log_move(code, before)
        self.publish.prune_pairs(code)

    def put(self, name: str, text: str) -> None:
        """Write the release asset (staged in the working directory); Exit when the upload failed."""
        self.publish.files.write_text(name, text)
        if self.publish.release("upload", self.publish.tag(), name, "--clobber") != 0:
            raise convergence_release.Exit(1)

    def asset_text(self, name: str) -> str:
        """The release asset's text, empty when it is absent; ReadFailed when it could not be read."""
        with self.publish.files.scratch("asset-") as directory:
            if not self.publish.github.optional("release", "download", self.publish.tag(), "--pattern", name, "--dir",
                                                directory, "--clobber", timeout="120"):
                return ""
            return self.publish.files.read_text(os.path.join(directory, name))

    def marker_text(self, marker: str) -> str:
        """The country's marker as it stands (empty: a first pin, or a marker that could not be read)."""
        try:
            return self.asset_text(marker)
        except convergence_release.ReadFailed:
            return ""

    def log_move(self, code: str, before: str) -> None:
        stamp = datetime.datetime.fromtimestamp(self.now(), datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
        try:
            self.put(MOVES, f"{self.asset_text(MOVES)}{stamp}\t{code}\t{before}\t{self.run}\n")
        except (convergence_release.ReadFailed, convergence_release.Exit):
            self.publish.say(f"::warning::could not write {MOVES} -- {code}'s move {before} -> {self.run} is not logged")

    def findings_files(self, code: str) -> List[str]:
        files = self.publish.files
        return served_files(code, files.under(self.directory) if files.is_dir(self.directory) else [])

    def no_finding(self, code: str) -> None:
        files = self.findings_files(code)
        alerts, refusal = findings_verdict(code, self.run, self.directory, files, [self.publish.files.read_text(path) for path in files])
        for alert in alerts:
            self.publish.say(alert)
        if refusal is not None:
            raise Refused(refusal)

    def archive_corpus(self, code: str) -> None:
        """The corpus half outlives the recording's 14-day artifact: archived for good first, or no pin."""
        left = int(self.deadline - self.now())
        if left <= 0:
            raise Refused(f"the pin's deadline (VERIFIED_PIN_SECONDS={self.seconds}) passed before its corpus was"
                          " archived")
        left = min(left, DOWNLOAD_MOST)
        with self.publish.files.scratch("corpus-") as corpus:
            # bounded as a whole: gh-optional's own bound is per attempt, and it asks again on a transient answer
            try:
                present = "present" if self.publish.github.optional(
                    "run", "download", self.run, "--name", f"scrape-fixtures-{code}", "--dir", corpus,
                    timeout=str(left), bound=float(left)) else "absent"
            except convergence_release.ReadFailed:
                present = "failed or past the pin's deadline"
            if present != "present" or not self.archived(code, os.path.join(corpus, f"scrapes-{code}.tar.gz")):
                raise Refused(f"recording {self.run}'s corpus (artifact scrape-fixtures-{code}: {present}) could not be"
                              " archived")

    def archived(self, code: str, corpus: str) -> bool:
        archive = self.publish.env.get("RECORDING_ARCHIVE_TAG") or "identity-recordings"
        name = f"scrapes-{code}-{self.run}.tar.gz"
        if not self.publish.files.is_file(corpus):
            self.publish.say(f"::error::no {corpus} to archive as {name} -- the pinned pair stays as it was")
            return False
        with self.publish.files.scratch("staged-") as staged:
            self.publish.files.link_file(corpus, os.path.join(staged, name))
            if self.publish.release("upload", archive, os.path.join(staged, name), "--clobber") != 0:
                self.publish.say(f"::error::could not archive {name} to release {archive} -- the pinned pair stays as it"
                                 " was")
                return False
        self.publish.say(f"archived {name} to release {archive}")
        return True

    def recorded(self, code: str) -> str:
        """The recording's own time as its leg wrote it into prod-latest, else the run's start."""
        try:
            text = self.asset_text(f"prod-latest-{code}.txt")
        except convergence_release.ReadFailed:
            text = ""
        return recorded_in(text, self.run) or self.publish.github.created_at(self.run)


def pinned_run(previous: str) -> str:
    """The run a marker pins (`none`: no marker)."""
    return f"{previous} none".split()[0]


def marker_text(pin: str, previous: str) -> str:
    """The marker: the pin's line, then the run of the pair it replaced (`<run> replaced by <new run>`), kept on a move
    and carried while the pin stays. Every reader takes the first line; the prune keeps every line's run."""
    run, before = pin.split()[0], pinned_run(previous)
    replaced = previous.splitlines()[1:2] if before == run else [f"{before} replaced by {run}"] * (before != "none")
    return "\n".join([pin] + replaced) + "\n"


def pinned_tree(names: Sequence[str], code: str, run: str) -> str:
    """The recording's pinned copy of the country's working tree among the release's asset `names`, or ""."""
    return next((n for n in names if re.match(rf"^enrichment-{code}-{run}\.tar\.(zst|gz)$", n)), "")


def served_files(code: str, paths: Sequence[str]) -> List[str]:
    """The country's served-corpus findings files among the `paths` of a directory's files, sorted."""
    return sorted(p for p in paths if os.path.basename(p).startswith(f"{code}-served-") and p.endswith(".txt"))


def recorded_in(text: str, run: str) -> str:
    """The recording's own time prod-latest's `text` (`<run> <time>` lines) gives for `run`, or ""."""
    rows = [line.split() for line in text.splitlines()]
    return next((r[1] for r in rows if len(r) > 1 and r[0] == run), "")


def findings_verdict(code: str, run: str, directory: str, files: List[str], texts: List[str]) -> Tuple[List[str], Optional[str]]:
    """What the recording's served-corpus findings (the files' `texts`) make the pin say, and why it is refused (None when
    it is not; an empty reason when the alert already said it): no served file proves nothing, any finding fails the legs."""
    if not any(f.endswith(f"/{code}-served-served.txt") for f in files):
        return [], (f"no served-corpus findings in recording {run}'s verify diagnostics ({directory}) --"
                    " nothing proves the gate's legs would pass on it")
    lines = [line for text in texts for line in text.splitlines() if not line.startswith("# corpus-run ")]
    found = sum(1 for line in lines if line)
    if found == 0:
        return [], None
    return ([f"::error::{code}: recording {run}'s verify found {found} served-corpus finding(s) (the"
             " data's, standing at the recording's own suite too, or the code's) -- the gate's strict"
             f" legs would fail every push on them; {code}'s pair stays as it was:",
             *["  " + third_field(line) for line in lines[:12]]], "")


def third_field(line: str) -> str:
    """`cut -f3`: a line with no tab whole, else its third tab-separated field (none: empty)."""
    fields = line.split("\t")
    return line if len(fields) == 1 else (fields[2] if len(fields) > 2 else "")
