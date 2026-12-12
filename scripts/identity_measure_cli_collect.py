"""COLLECTING a run for identity-measure (scripts/identity_measure_cli.py): its identity-takes-<cc> artifacts downloaded
once into the shared cache (under scripts/identity-tools's locked: two agents collecting one run never download
into, or read, the same directory at once), its takes rows' conclusions, the classification with the head's
judgements (or the checkout's, for --run), and where its time went."""
from __future__ import annotations

import json
import os
import shlex
from typing import List, Optional

from processes import tool_shell
from seams import tool_files
from identity_measure_cli_context import JUDGEMENTS, TAKES_ROW_JQ, Context, Die, say
from identity_measure_cli_collect_values import (JudgementsFrom, first_line_or_none, judgements_source, phases_text,
                                                 takes_conclusions, timings_report)
from identity_measure_cli_results import read_stripped

# Run under the lock (scripts/tool-conventions's gh-download: bounded, a failed read asked again; absent, its 3, a
# run without takes; a failed read, 1, no answer).
DOWNLOAD = '''c={cache}; dl="$c/artifacts"
if [ -f "$c/downloaded" ]; then :; else
  rm -rf "$dl"; mkdir -p "$dl"
  {conventions} gh-download {timeout} run download {run} --pattern 'identity-takes-*' --dir "$dl"
  case $? in
    0) touch "$c/downloaded" ;;
    3) echo "identity-measure: run {run}: no identity-takes artifact to download (a run from before the takes rows uploaded theirs?)" >&2 ;;
    *) echo "identity-measure: could not download run {run}'s identity-takes artifacts (gh failed or timed out)" >&2; false ;;
  esac
fi'''
# Where a measurement's time went: the run's wait for runners (from its first job's start: on the main lane it also
# waits for the lane) and its length, and each takes row's job (and its base row's).
TIMINGS_JQ = '''
    def s: if . == null or . == "" then null else fromdateiso8601 end;
    ([.jobs[].startedAt | s | select(. != null)] | min) as $first |
    "run: created \\(.createdAt), waited for runners \\(($first - (.createdAt|s)) // "?")s, then ran \\(((.updatedAt|s) - $first) // "?")s",
    (.jobs[] | select(.name | test(" / takes(-base)?( \\\\([a-z-]+\\\\))?$")) |
      "  \\(.name): \\(((.completedAt|s) - (.startedAt|s)) // "?")s \\(.conclusion // "unfinished")")'''


class Collector:
    def __init__(self, c: Context) -> None:
        self.c = c

    def collect(self, run: str, commit: str, checkout: bool = False) -> int:
        """The run's takes rows classified: the verdict (its table on stdout). `checkout`: with this checkout's
        judgements, committed or not (--run re-classifies an older run with the judgements made since)."""
        scratch = self.c.scratch_dir()
        rows, judgements, table = (os.path.join(scratch, n) for n in ("rows.json", "identity-judgements.tsv", "table.txt"))
        self.c.files.make_directories(self.c.measured(run))
        url = self.run_url(run)
        self.write_rows(run, rows)
        if not self.download(run):
            raise Die(f"run {run}'s takes could not be downloaded (above)")
        self.judgements(commit, judgements, checkout)
        dl = self.c.measured(run, "artifacts")
        verdict = self.c.classify(dl, judgements, rows, table, [
            "--run-url", url, "--moved-out", self.c.measured(run, "moved"),
            "--transient-out", self.c.measured(run, "transient"), "--kind", "full"])
        self.c.state.collected_table, self.c.state.collected_judgements = table, judgements
        self.timings(run, dl)
        return verdict

    def run_url(self, run: str) -> str:
        url = self.c.gh(["run", "view", run, "--json", "url", "--jq", ".url"])
        if url is None:
            raise Die(f"could not read run {run}")
        return url.strip()

    def write_rows(self, run: str, rows: str) -> None:
        jobs = self.c.gh(["run", "view", run, "--json", "jobs", "--jq",
                          TAKES_ROW_JQ + '(.jobs // [])[] | (.name | takes_country) as $c | [$c, .conclusion] | @tsv'])
        if jobs is None:
            raise Die(f"could not read run {run}'s jobs")
        self.c.files.write_text(rows, json.dumps(takes_conclusions(jobs)))

    def download(self, run: str) -> bool:
        script = DOWNLOAD.format(cache=shlex.quote(self.c.measured(run)), timeout=int(self.c.gh_timeout), run=run,
                                 conventions=shlex.quote(os.path.join(tool_shell.ROOT, tool_shell.CONVENTIONS)))
        return self.c.identity("locked", [f"measure-{run}", "bash", "-c", script]).code == 0

    def judgements(self, commit: str, path: str, checkout: bool) -> None:
        own = self.own_judgements()
        if judgements_source(checkout, self.c.files.is_file(own)) is JudgementsFrom.CHECKOUT:
            self.c.files.copy_file(own, path)
            say(f"classifying with this checkout's judgements ({own})")
        else:
            self.committed_judgements(commit, path)

    def own_judgements(self) -> str:
        return os.path.join(str(self.c.git.out("rev-parse", "--show-toplevel", quiet=True) or "").strip(), JUDGEMENTS)

    def committed_judgements(self, commit: str, path: str) -> None:
        if not self.c.judgements_into(commit, path):
            raise Die("no judgements to classify with")

    def timings(self, run: str, dl: str) -> None:
        """On stderr (the table, or --json, stays alone on stdout): the run's, each takes row's, and each row's phases
        from identity-takes-check's timings.tsv -- which a stored result spared ("reused") and which were resolved."""
        times = self.c.gh(["run", "view", run, "--json", "createdAt,startedAt,updatedAt,jobs", "--jq", TIMINGS_JQ])
        if times is None:
            say(f"run {run}: could not read its timings")
            return
        say_lines(timings_report(run, times, phase_lines(self.c.files, dl)))


def say_lines(lines: List[str]) -> None:
    for line in lines:
        say(line)


def takes_files(files: tool_files.Files, root: str, name: str) -> List[str]:
    """The `name` file of each `identity-takes-*` directory under `root` that holds one, sorted by path."""
    found = (os.path.join(root, d, name) for d in files.list(root) if d.startswith("identity-takes-")) if files.is_dir(root) else ()
    return [path for path in found if files.is_file(path)]


def phase_lines(files: tool_files.Files, dl: str) -> List[str]:
    return [phases_text(os.path.basename(os.path.dirname(path)), files.read_text(path)) for path in takes_files(files, dl, "timings.tsv")]


def first_base(c: Context, run: str) -> Optional[str]:
    """The base a run's takes rows resolved, from its first artifact's base.txt."""
    paths = takes_files(c.files, c.measured(run, "artifacts"), "base.txt")
    return first_line_or_none(read_stripped(c.files, paths[0])) if paths else None
