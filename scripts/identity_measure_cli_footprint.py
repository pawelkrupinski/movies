"""THE FOOTPRINT MEASURE of identity-measure (--footprint; scripts/identity_measure_cli.py, its header): a title-rule
change proved, on the laptop, to move no take -- the base's stored title readings, one trace a country, read again
under the head's rules (services.movies.NormalizerTraceCheck, compiled in the head's tree) -- or said why the full
measure must decide."""
from __future__ import annotations

import gzip
import json
import os
import shlex
import sys
from functools import partial
from typing import Callable, Dict, List, Optional, Tuple

import tool_process
from processes import tool_python
from seams import tool_files
from identity_measure_cli_context import HERE, Context, say
from identity_measure_cli_footprint_values import (Channel, Emission, Readings, cached_trace_name, check_report,
                                                   find_trace_asset, missing_trace_message, tree_key, unmoved_files,
                                                   unmoved_rows)
from identity_measure_cli_paths import TakePaths
from identity_measure_cli_results import Results

TITLE_RULES = "common/src/main/scala/services/titles/rules/"
TRACE_CHECK = "testkit/src/main/scala/services/movies/NormalizerTraceCheck.scala"
# testkit's runtime classpath in the head's tree, compiled once (sbt only when a source is newer, under a JVM slot),
# then the JVM every identity tool runs in (scripts/identity-tools java-words), one word a line
CLASSPATH = r'''tree=$1 cp=$1/target/identity-tools/testkit-classpath log=$1/target/identity-tools/testkit-sbt.log
if ! [ -s "$cp" ] || [ -n "$(find "$tree/geodata/src" "$tree/common/src" "$tree/identity/src" "$tree/testkit/src" "$tree/build.sbt" -newer "$cp" -name '*.s*' -print -quit 2> /dev/null)" ]; then
  mkdir -p "$(dirname "$cp")"
  echo "identity-measure: footprint: compiling the head's title rules in $tree" >&2
  if ! "$IDENTITY_GATE" slot identity-measure -- bash -c 'cd "$1" && log=$2 && shift 2 && exec sbt "$@" > "$log" 2>&1' _ "$tree" "$log" \
      $("$IDENTITY_GATE" cpu-options | sed 's/^/-J/') -batch "testkit/compile" "export testkit/Runtime/fullClasspath"; then
    tail -20 "$log" >&2; echo "identity-measure: footprint: the head's compile failed ($log)" >&2; false
  else
    grep -E '^/[^ ]*testkit/target/' "$log" | tail -n 1 > "$cp"
    [ -s "$cp" ] || { rm -f "$cp"; echo "identity-measure: footprint: no classpath in sbt's output ($log)" >&2; false; }
  fi
fi && head -1 "$cp" && "$IDENTITY_TOOLS" java-words'''


def rule_path(path: str) -> bool:
    """Whether the resolve reads a change there only through the title normaliser's readings."""
    if path == TITLE_RULES + "TitleRulePlaceholders.scala":  # FormatTags reads it directly
        return False
    return path in ("common/src/main/resources/title-rules.tsv",
                    "common/src/main/scala/services/titles/TitleNormalizer.scala") \
        or (path.startswith(TITLE_RULES) and path.endswith(".scala"))


class Footprint:
    def __init__(self, c: Context, paths: TakePaths, results: Results) -> None:
        self.c, self.paths, self.results = c, paths, results
        self.release = c.env.get("TAKES_RELEASE_TAG") or "identity-takes"
        self.started = c.clock()

    def measure(self) -> Optional[int]:
        """The verdict when no take can move (its table printed); None (said why) when the full measure decides."""
        self.started = self.c.clock()
        if not self.title_rules_only():
            return None
        traces = self.traces()
        check = self.check_command() if traces else None
        if traces is None or check is None:
            return None
        out = self.c.scratch_dir()
        moved: List[str] = []
        for cc, trace in traces:
            verdict = self.check(check, cc, trace, out)
            if verdict is Readings.UNCHECKED:
                return None
            moved += [cc] if verdict is Readings.OTHERWISE else []
        if moved:
            say(f"footprint: {','.join(moved)} can move -- the full measure decides ({self.spent()}s spent)")
            return None
        return self.unmoved([cc for cc, _ in traces], out)

    def spent(self) -> int:
        return int(self.c.clock() - self.started)

    def title_rules_only(self) -> bool:
        s = self.c.state
        patterns = self.paths.patterns(s.commit)
        if patterns is None:
            say(f"footprint: {s.commit} has no .github/convergence-paths.txt -- the full measure")
            return False
        for path in self.paths.moving(s.base, s.commit, patterns):
            if not rule_path(path):
                say(f"footprint: {path} can move a take outside the title rules -- no trace says what it decides: the "
                    "full measure")
                return False
        return True

    def traces(self) -> Optional[List[Tuple[str, str]]]:
        """The base's traces, one a footprint country, over the recording: --traces' or the release's."""
        given = self.c.o.traces
        return self.given_traces(given) if given else self.released()

    def given_traces(self, given: str) -> Optional[List[Tuple[str, str]]]:
        found = self.each_country(partial(self.given_trace, given=given))
        return found if found is not None and self.code() else None

    def given_trace(self, cc: str, given: str) -> Optional[str]:
        path = os.path.join(given, f"{cc}.jsonl.gz")
        if not usable_file(self.c.files, path):
            say(f"footprint: no {path} -- the full measure")
            return None
        say(f"footprint: {cc}'s base readings: {path} (--traces: you vouch they are {self.c.state.base[:9]}'s)")
        return path

    def each_country(self, lookup: Callable[[str], Optional[str]]) -> Optional[List[Tuple[str, str]]]:
        """(country, the lookup's trace) for every footprint country; None at the first the lookup has none of."""
        found: List[Tuple[str, str]] = []
        for cc in self.c.state.countries.split(","):
            trace = lookup(cc)
            if trace is None:
                return None
            found.append((cc, trace))
        return found

    def code(self) -> Optional[str]:
        """The takes check's identity paths' tree at the base: the key a side's trace is stored under."""
        done = self.c.runner.capture(tool_process.Command(
            tool_python.isolated(os.path.join(HERE, "ci", "identity_takes_check_paths.py")), self.c.env))
        key = tree_key(self.base_listing(done.stdout.split()))
        if key is None:
            say("footprint: no identity paths in the takes check -- the full measure")
        return key

    def base_listing(self, paths: List[str]) -> Optional[str]:
        return self.c.git.out("ls-tree", "-r", self.c.state.base, "--", *paths, quiet=True) if paths else None

    def released(self) -> Optional[List[Tuple[str, str]]]:
        code = self.code()
        names = self.c.gh(["release", "view", self.release, "--json", "assets", "--jq",
                           '.assets | sort_by(.createdAt) | reverse | .[] | "\\(.name) \\(.size)"']) if code else None
        if code and names is None:
            say("footprint: could not list the release's traces -- the full measure")
        if not code or names is None:
            return None
        return self.each_country(partial(self.trace, code=code, names=names))

    def trace(self, cc: str, code: str, names: str) -> Optional[str]:
        s = self.c.state
        found = find_trace_asset(names, cc, code, s.recording)
        if found is None:
            say(missing_trace_message(cc, code, s.base, s.recording))
            return None
        asset, size = found
        trace = os.path.join(self.c.cache, "footprint", cached_trace_name(asset, size))
        if not self.cached_or_downloaded(asset, trace):
            say(f"footprint: could not download {asset} -- the full measure")
            return None
        say(f"footprint: {cc}'s base readings: {asset}")
        return trace

    def cached_or_downloaded(self, asset: str, trace: str) -> bool:
        return usable_file(self.c.files, trace) or self.download(asset, trace)

    def download(self, asset: str, trace: str) -> bool:
        part = trace + ".part.gz"
        try:
            return self.unpack(asset, part, trace)
        except (OSError, EOFError):  # a truncated gzip is a failed download, not a crash
            return False
        finally:
            self.c.files.remove(part)

    def unpack(self, asset: str, part: str, trace: str) -> bool:
        if not self.c.github.download(self.release, asset, part, 1800):
            return False
        self.c.files.replace_bytes(trace, gzip.decompress(self.c.files.read_bytes(part)))
        return True

    def check_command(self) -> Optional[List[str]]:
        """NormalizerTraceCheck in the head's tree (IDENTITY_MEASURE_TRACE_CHECK: a test's stand-in, no tree or JVM)."""
        given = self.c.env.get("IDENTITY_MEASURE_TRACE_CHECK")
        if given:
            return [given]
        laid = self.c.identity("tree", [self.c.state.commit, TRACE_CHECK])
        if laid.code != 0 or not laid.stdout.strip():
            say(f"footprint: could not lay out {self.c.state.commit[:9]} -- the full measure")
            return None
        built = self.c.bash(CLASSPATH.replace("$1", shlex.quote(laid.stdout.strip().split("\n")[-1])))
        words = built.stdout.splitlines()
        if built.code != 0 or len(words) < 2:
            return None
        return [*words[1:], "-cp", words[0], "services.movies.NormalizerTraceCheck"]

    def check(self, check: List[str], cc: str, trace: str, out: str) -> Readings:
        """Whether the country's readings read otherwise (or cannot be made again); UNCHECKED when they could not be
        checked."""
        differ, log = os.path.join(out, f"differ-{cc}.tsv"), os.path.join(out, f"check-{cc}.txt")
        rc = self.c.runner.run(tool_process.Command([*check, "--out", differ, trace], self.c.env, log=log))
        report = check_report(cc, rc, read_lenient(self.c.files, log), read_lenient(self.c.files, differ), differ)
        for emission in report.emissions:
            emit(emission)
        return report.readings

    def unmoved(self, countries: List[str], out: str) -> int:
        """No take can move: the measure's own table, every footprint country unmoved."""
        s = self.c.state
        write_files(self.c.files, out, unmoved_files(s.base, countries))
        judgements, rows, table = (os.path.join(out, "identity-judgements.tsv"), os.path.join(out, "rows.json"),
                                   os.path.join(out, "table.txt"))
        self.c.judgements_into(s.commit, judgements)
        say(f"footprint: proved in {self.spent()}s")
        self.c.say_commit_and_base()
        self.c.files.write_text(rows, json.dumps(unmoved_rows(countries)))
        rc = self.c.classify(out, judgements, rows, table, ["--kind", "footprint"])
        self.results.store("footprint", rc, "footprint", table)
        return rc


def usable_file(files: tool_files.Files, path: str) -> bool:
    return files.is_file(path) and files.size(path) > 0


def read_lenient(files: tool_files.Files, path: str) -> str:
    """The file's text, undecodable bytes replaced; nothing when there is none."""
    try:
        return files.read_text(path, errors="replace")
    except FileNotFoundError:
        return ""


def write_files(files: tool_files.Files, out: str, contents: Dict[str, str]) -> None:
    for name, content in contents.items():
        files.write_text(os.path.join(out, name), content)


def emit(emission: Emission) -> None:
    if emission.channel is Channel.STDERR:
        sys.stderr.write(emission.text)
    else:
        say(emission.text)
