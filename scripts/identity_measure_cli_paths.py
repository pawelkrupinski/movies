"""THE PATHS THAT CAN MOVE A TAKE, and what identity-measure (scripts/identity_measure_cli.py) reads off them: REUSE (an
earlier measurement of the same change, main moved only outside them) and THE FOOTPRINT (the countries a change can
move a take in). The patterns are the convergence paths less the judgements and the CI plumbing a leg runs (.github/,
scripts/): a change there makes a run fail or report differently, never resolve differently -- 2026-10-15 a landing
re-measured a083 for 13 minutes because main had moved only convergence-setup.sh and its siblings. The takes check's own
scripts stay: they write the takes the measurement reads. And what the takes check reads that no convergence path names
(identity_measure_cli_reuse_test.py holds this list to the takes check's): the resolve dump and its shadow
(worker/src/it), the ratchet spec the final takes run, and the captures they replay (identity-unmatched/;
expected-matches.tsv is the ratchet's output, regenerated from the judgements)."""
from __future__ import annotations

import os
from functools import partial
from typing import Dict, List, Optional, Tuple

from cli import tool_countries
from seams import tool_files
import tool_process
from identity_measure_cli_context import HERE, Context
from identity_measure_cli_path_values import (PathMatch, footprint_countries, holds_countries, lines_of, names_recording,
                                              parse_entry, patch_id, path_match, patterns_text, present, reuse_hours,
                                              visible)

MATCHES = os.path.join(os.path.dirname(HERE), ".github", "actions", "changed-paths", "matches.sh")
class TakePaths:
    def __init__(self, c: Context) -> None:
        self.c = c
        self.written: Dict[str, Optional[str]] = {}

    def patterns(self, ref: str) -> Optional[str]:
        """The take-moving patterns at `ref`, as a file (matches.sh's dialect); None when it has no convergence paths."""
        if ref not in self.written:
            self.written[ref] = self._write(ref)
        return self.written[ref]

    def _write(self, ref: str) -> Optional[str]:
        text = patterns_text(self.c.git.out("show", f"{ref}:.github/convergence-paths.txt", quiet=True))
        if text is None:
            return None
        path = os.path.join(self.c.scratch_dir(), "patterns")
        self.c.files.write_text(path, text)
        return path

    def matches(self, patterns: str, paths: List[str]) -> PathMatch:
        """Whether any of `paths` is a take-moving path; UNKNOWN when matches.sh failed."""
        done = self.c.runner.capture(tool_process.Command([MATCHES, patterns], self.c.env, input=lines_of(paths)))
        return path_match(done.code, done.stdout)

    def changed(self, a: str, b: str) -> Optional[List[str]]:
        out = self.c.git.out("diff", "--name-only", "--no-renames", a, b, quiet=True)
        return None if out is None else [line for line in out.splitlines() if line]

    def moving(self, a: str, b: str, patterns: str) -> List[str]:
        """The files a..b changed that can move a take."""
        paths = self.changed(a, b) or []
        return taking(paths, [self.moves(patterns, path) for path in paths])

    def moves(self, patterns: str, path: str) -> bool:
        """Whether `path` can move a take."""
        return self.matches(patterns, [path]) is PathMatch.MOVES

    def change_id(self, base: str, head: str, patterns: str) -> str:
        """base..head as one patch-id over its take-moving files; "empty" when it touches none; "" when none is made."""
        files = self.moving(base, head, patterns)
        if not files:
            return "empty"
        diff = present(self.c.git.out("diff", "--no-renames", base, head, "--", *files, quiet=True))
        done = self.c.runner.capture(tool_process.Command(["git", "patch-id", "--stable"], self.c.env, input=diff))
        return patch_id(done.code, done.stdout)

    def reuse_root(self) -> str:
        return os.path.join(self.c.cache, "measure", "reuse")

    def store(self, base: str, head: str, run: str, dispatched: int) -> None:
        """The run answers this change from this base, written whole."""
        downloaded = self.c.files.is_file(self.c.measured(run, "downloaded"))
        change = self.storable_change(base, head, downloaded)
        if change:
            write_entry(self.c.files, os.path.join(self.reuse_root(), change), base, f"{run}\t{head}\t{dispatched}\n")

    def storable_change(self, base: str, head: str, downloaded: bool) -> str:
        """The change id a downloaded run can answer, "" when it answers nothing."""
        return self.change_for(base, head, self.patterns(base)) if downloaded else ""

    def change_for(self, base: str, head: str, patterns: Optional[str]) -> str:
        """The change id over `patterns`; "" when the ref has none."""
        return self.change_id(base, head, patterns) if patterns is not None else ""

    def find(self, base: str, head: str) -> Optional[Tuple[str, str]]:
        """(run, stored base) of a stored measurement answering base..head; None when none does."""
        patterns = self.patterns(base)
        change = self.change_for(base, head, patterns)
        if not patterns or not change:  # a stored measurement is looked up by both
            return None
        directory = os.path.join(self.reuse_root(), change)
        return self.first_answer(directory, stored_bases(self.c.files, directory), base, head, patterns)

    def first_answer(self, directory: str, bases: List[str], base: str, head: str, patterns: str) -> Optional[Tuple[str, str]]:
        """(run, stored base) of the newest stored measurement (`bases`, newest first) that answers base..head."""
        for b0 in bases:
            stored = read_entry(self.c.files, os.path.join(directory, b0))
            if stored and self.answers(b0, stored, base, head, patterns):
                return stored[0], b0
        return None

    def answers(self, b0: str, stored: Tuple[str, str, int], base: str, head: str, patterns: str) -> bool:
        run, h0, at = stored
        checks = (partial(self.current, run, at), partial(self.holds_commits, b0, h0),
                  partial(self.unmoved_from, b0, h0, base, head, patterns))
        return all(check() for check in checks)  # in order, each asked only when the ones before it held

    def holds_commits(self, b0: str, h0: str) -> bool:
        """This clone still holds the stored base and head commits (a path missing at a revision is no answer)."""
        return all(self.c.git.ok("cat-file", "-e", f"{sha}^{{commit}}", quiet=True) for sha in (b0, h0))

    def current(self, run: str, at: int) -> bool:
        """The stored run is young enough (IDENTITY_MEASURE_REUSE_HOURS) and measured every country asked."""
        max_age = reuse_hours(self.c.env.get("IDENTITY_MEASURE_REUSE_HOURS")) * 3600
        return int(self.c.clock.wall()) - at <= max_age and self.holds_every_country(run)

    def unmoved_from(self, b0: str, h0: str, base: str, head: str, patterns: str) -> bool:
        """No take-moving file differs between the stored base and this base, nor between the stored head and this head."""
        return self.unmoved(b0, base, patterns) and self.unmoved(h0, head, patterns)

    def holds_every_country(self, run: str) -> bool:
        """The run measured every country asked, over the pinned pair (a named recording answers nothing else)."""
        artifacts = self.c.measured(run, "artifacts")
        if not self.c.files.is_file(self.c.measured(run, "downloaded")):
            return False
        directories = artifact_directories(self.c.files, artifacts)
        named = [named_recording(self.c.files, os.path.join(artifacts, d, "recording.txt")) for d in directories]
        return holds_countries(self.c.state.countries, set(directories), named)

    def unmoved(self, a: str, b: str, patterns: str) -> bool:
        files = self.changed(a, b)
        return files is not None and self.matches(patterns, files) is PathMatch.NONE_MOVE

    def footprint(self, base: str, head: str) -> str:
        """The countries the change can move a take in, in the tools' order; empty when none."""
        patterns = self.patterns(base)
        if patterns is None:
            return ",".join(tool_countries.CODES)
        top = present(self.c.git.out("rev-parse", "--show-toplevel", quiet=True)).strip()
        done = self.c.runner.capture(tool_process.Command(
            ["python3", os.path.join(HERE, "ci", "identity_impact.py"), "countries", base, head, "--tree", top],
            self.c.env, input=lines_of(self.moving(base, head, patterns))))
        return footprint_countries(done.code, done.stdout)


def write_entry(files: tool_files.Files, directory: str, base: str, text: str) -> None:
    """A stored measurement, written whole under its base's name."""
    files.replace_text(os.path.join(directory, base), text)


def stored_bases(files: tool_files.Files, directory: str) -> List[str]:
    """The bases stored under a change, newest first; none when it has no directory."""
    if not files.is_dir(directory):
        return []
    return sorted(visible(files.list(directory)), key=lambda e: files.mtime(os.path.join(directory, e)), reverse=True)


def artifact_directories(files: tool_files.Files, artifacts: str) -> List[str]:
    """The directories a run's artifacts hold (the countries' takes, each with its recording note), sorted."""
    try:
        names = files.list(artifacts)
    except OSError:
        return []
    return list(filter(lambda d: files.is_dir(os.path.join(artifacts, d)), names))


def read_entry(files: tool_files.Files, path: str) -> Optional[Tuple[str, str, int]]:
    return parse_entry(files.read_text(path).partition("\n")[0])


def named_recording(files: tool_files.Files, path: str) -> bool:
    try:
        return names_recording(files.read_text(path).splitlines())
    except OSError:
        return False


def taking(items: List[str], flags: List[bool]) -> List[str]:
    """The items whose flag is set."""
    return [item for item, flag in zip(items, flags) if flag]
