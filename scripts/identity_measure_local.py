#!/usr/bin/env python3
"""THE IDENTITY MEASURE, LOCALLY: scripts/identity-measure's whole-corpus base-vs-head verdict with no GitHub -- the
same resolve (integration.IdentityResolveDump, the model's takes), the same final takes (the unmatched-cluster
ratchet's --measure) and the same diff (scripts/ci/identity_takes_diff.py) the convergence suite's `takes` rows run,
over a recording already in the identity cache.

  scripts/identity-measure-local --base REF [--head REF] [--countries pl,de,uk,us,es] [--recording RUN] [--out DIR]

  --base       the commit to measure against (required: no commit status is read to find one)
  --head       the commit measured (default HEAD)
  --countries  default every country the recording holds
  --recording  a "Record scrape fixtures" run whose laid pair is cached
               ($KINOWO_IDENTITY_CACHE/recordings/<run>/pair, as identity-slice lays it); default the newest cached one
  --out        default target/identity-measure-local/<recording>/<base>..<head> (…-live with --live-gaps)
  --live-gaps  ask TMDB and IMDb live what the recording cannot answer, at both refs alike: the measure of a change that
               asks NEW questions (a search spelling, a query), which a hermetic replay answers with nothing. Needs
               TMDB_API_KEY (`secrets run movies TMDB_API_KEY -- scripts/identity-measure-local … --live-gaps`); CI's
               convergence fill records those answers once GitHub can run it

Each ref resolves in a detached worktree of its own, its compile seeded from the newest local build (sbt-warm --seed),
in ONE sbt session over a mongod of its own (scripts/it-local.sh): every country's dump, then the ratchet's final
takes. A ref's takes are a pure function of the commit and the recording, so they are SHARED across checkouts: kept in
$KINOWO_IDENTITY_CACHE/measure-local/<recording>/<sha>/whole/ (each country's dump on its own, the final takes per
country set) with the ref's worktree beside them, and <out>/<sha> links to them for reading. A ref another run is
resolving is waited for (<sha>.flock's lock, held over its worktree, its build and its writes), not resolved twice
(agents measuring against one base resolved it five times over on 2026-10-18), and each resolve
holds one of the machine's JVM slots with its sbt sized for KINOWO_JVM_CPUS cores (scripts/jvm-gate). --live-gaps
answers change with time, so those resolves stay in <out>.

CONCURRENT RUNS ARE SAFE (2026-10-21: three heavy slots, one base..head measured on several recordings at once, and
runs sharing an out dir read each other's recording through its re-pointed links -- NOT LANDABLE over thousands of
listings "on one side only", and as easily a LANDABLE over the wrong recording). So: a resolve writes into a staging
directory of its own and moves each dump, and the final takes, into whole/ only once its sbt session exited 0 -- a
file in whole/ is finished, and never rewritten (one killed mid-write, a dump cut short, was taken for a finished one
by the next run); the verdict reads whole/'s files by their own paths, never through <out>'s links; and what is this
run's alone (the judgements, the classified layout) lives in a directory of this run's own. Takes cached before
whole/ (in <sha>/ itself) are not trusted: they are resolved again. Prints each country's model and final
verdicts as identity_takes_diff.py words them, and exits 1 when any fails (a right take lost or turned wrong, a new
wrong take, an unjudged move), 0 when none does, 2 on a usage or setup error.

The verdict is scripts/identity_measure.py's, as CI's measure classifies it (cure, right lost, right->wrong, new
wrong, gained...), after each country's identity_takes_diff.py report. BLIND SPOT, as in CI: the final stage replays
only the checked-in capture's clusters (the ones the model left unmatched when it was captured), so a listing the head
newly leaves unmatched at the model stage never reaches it -- a final 0 there is "not seen", not "the agreement refilled
it"; the model rows bound what is served.

What it does not do that CI does: read the base from the commit statuses, reuse a stored base, run the corpus-shape
specs. A FALLBACK ONLY (the user, 2026-10-21: heavy work runs on CI): measure with scripts/identity-measure
(--recording RUN for the same recording), and run this only for what that cannot do, under the machine's JVM
slots (scripts/jvm-gate slot, around the session's bash). scripts/identity-measure is the verdict of record.
AND ITS REPLAY IS NOT CI'S ON A MAC: a recording's tree holds paths that differ only by case (PL 528: 450+, e.g.
suggestion/l/Lalka.json beside lalka.json), and a case-insensitive APFS keeps one of each pair -- 528 PL resolved here
left 568 searches unanswered that CI answers, and took one listing to another film (2026-10-21)."""
from __future__ import annotations

import fcntl
import os
import sys
from contextlib import suppress
from dataclasses import dataclass, field
from typing import IO, Dict, List, Mapping, Optional, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
from cli import tool_countries  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from processes import tool_python  # noqa: E402
from identity_measure_local_decisions import (  # noqa: E402
    TOOL, Failed, Kept, cache_of, chosen_recording, countries_in, first_exception, kept_moves, landing,
    lock_limits, session_lines, waiting)

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
JUDGEMENTS = "test/resources/fixtures/identity-judgements.tsv"
BLIND_SPOT = ("identity-measure-local: the final stage replays the checked-in capture's clusters only -- a listing the "
              "head newly\n  leaves unmatched at the model stage never reaches it, so its final 0 means not seen, not "
              "refilled: the model rows\n  bound what is served.")

DUMP = "worker/IntegrationTest/runMain integration.IdentityResolveDump"
RATCHET = "worker/IntegrationTest/runMain scripts.UnmatchedClustersRatchet"
# the session, run under a JVM slot (scripts/jvm-gate slot): the compile seeded from the newest local build, the commands in
# one it-local.sh session; its status is the commands'
SESSION = '''gate=$1 tree=$2 log=$3; shift 3
[ -x "$tree/scripts/sbt-warm" ] && ( cd "$tree" && scripts/sbt-warm --seed ) > "$log" 2>&1
( cd "$tree" && SBT_OPTS="${SBT_OPTS:-} $("$gate" cpu-options)" scripts/it-local.sh "$@" ) >> "$log" 2>&1'''


def say(line: str, err: bool = False) -> None:
    print(line, file=sys.stderr if err else sys.stdout, flush=True)


def nonempty(files: Files, path: str) -> bool:
    """`[ -s path ]`."""
    try:
        return files.size(path) > 0
    except OSError:
        return False


def link(files: Files, target: str, name: str) -> None:
    """`ln -sfn target name`: a file or link in the way goes; a directory stays, and the symlink then refuses it."""
    with suppress(IsADirectoryError, PermissionError):
        files.remove(name)
    os.symlink(target, name)


class Measure:
    """What one run measures: the refs, the recording's laid pair, the countries, where its takes are kept and read."""

    def __init__(self, runner: tool_process.Runner, env: Dict[str, str], repo: str, cache: str, files: Files) -> None:
        self.runner, self.env, self.repo, self.cache, self.files = runner, env, repo, cache, files
        self.base = self.head = self.recording = self.pair = self.out = self.store = ""
        self.countries: List[str] = []

    def git(self, *args: str) -> Optional[str]:
        return tool_git.Git(self.runner, self.env, self.repo).out(*args, quiet=True)

    def short(self, ref: str) -> str:
        sha = self.git("rev-parse", "--short=12", f"{ref}^{{commit}}")
        if sha is None:
            raise Failed(f"no commit {ref}")
        return sha.strip()

    def ratchet_key(self) -> str:
        return "-".join(sorted(self.countries))

    def whole(self, sha: str) -> str:
        """Where a ref's finished takes are: each file whole, moved in, never rewritten."""
        return os.path.join(self.store, sha, "whole")

    def read_links(self, sha: str, log: str, log_exists: bool) -> List[Tuple[str, str]]:
        """(target, name) of <out>/<sha>'s links to the shared takes (and its log, when it has one): for reading them."""
        whole = self.whole(sha)
        links = [(f"{whole}/decisions-{cc}.jsonl", os.path.join(self.out, sha, f"decisions-{cc}.jsonl"))
                 for cc in self.countries]
        links.append((f"{whole}/ratchet-{self.ratchet_key()}", os.path.join(self.out, sha, "ratchet")))
        own_log = os.path.join(self.out, f"{sha}.log")
        return links + ([(log, own_log)] if log_exists and log != own_log else [])

    def classified_links(self, run: str) -> List[Tuple[str, str, str]]:
        """(directory, decisions, final takes) of each side of each country, as each takes row's artifact lays them."""
        return [(os.path.join(run, "classified", f"identity-takes-{cc}", side), f"{self.whole(sha)}/decisions-{cc}.jsonl",
                 f"{self.whole(sha)}/ratchet-{self.ratchet_key()}/ratchet-takes.tsv")
                for cc in self.countries for side, sha in (("base", self.base), ("head", self.head))]


def install(files: Files, move: Kept, staging: str, whole: str) -> None:
    """One staged name into whole/: a file replaces the one there, the final takes' directory the old directory."""
    target = os.path.join(whole, move.name)
    if move.directory:
        files.remove_tree(target)
    files.move(os.path.join(staging, move.name), target)


class Resolver:
    def __init__(self, m: Measure) -> None:
        self.m = m
        self.held: Optional[IO[str]] = None
        self.held_path = ""
        self.staging = ""

    def close(self) -> None:
        if self.staging:
            self.m.files.remove_tree(self.staging)
            self.staging = ""
        self.unlock()

    def lock(self, path: str) -> None:
        """`until jvm_lock <path>; do …; done`: this process holds its kernel lock, its pid written in."""
        bound, poll = lock_limits(self.m.env)
        deadline = machine.monotonic() + bound
        name = os.path.basename(path)[:-len(".flock")]
        waited = False
        while (f := try_lock(path)) is None:
            announce(waiting(name, read(self.m.files, path), machine.monotonic(), deadline, waited, bound))
            waited = True
            machine.sleep(poll)
        f.truncate(0)
        f.write(f"{os.getpid()}\n")
        f.flush()
        self.held, self.held_path = f, path

    def unlock(self) -> None:
        if self.held is not None:
            self.held.truncate(0)
            self.held.close()
            self.held, self.held_path = None, ""

    def commands(self, sha: str) -> List[str]:
        """What is missing of the ref's takes: each country's dump, then this country set's final takes."""
        m, whole, key = self.m, self.m.whole(sha), self.m.ratchet_key()
        wanted = [f"{DUMP} --out {self.staging} --full {cc} --corpus-dir {m.pair}/corpus --fixtures {m.pair}"
                  for cc in m.countries if not nonempty(m.files, f"{whole}/decisions-{cc}.jsonl")]
        if not nonempty(m.files, f"{whole}/ratchet-{key}/ratchet-takes.tsv"):
            wanted.append(f"{RATCHET} --measure --out {self.staging}/ratchet-{key} --countries {','.join(m.countries)}")
        return wanted

    def resolve(self, sha: str) -> bool:
        """Every country's model takes and the final ones, in the ref's own worktree, shared across checkouts."""
        whole = self.m.whole(sha)
        self.m.files.make_directories(whole)
        self.lock(os.path.join(self.m.store, f"{sha}.flock"))
        # each country's dump and the final takes for this country set are a pure function of the commit and the
        # recording: what any run already resolved is kept, and only what is missing is resolved -- into a staging
        # directory, moved into whole/ once the session succeeded
        self.staging = self.m.files.new_directory(os.path.join(self.m.store, sha), ".staging.")
        if not self.session(sha, self.commands(sha)):
            self.close()
            return False
        self.close()
        self.links(sha)
        return self.finished(sha)

    def session(self, sha: str, commands: List[str]) -> bool:
        """The commands in one sbt session in the ref's worktree; False only when its worktree could not be made."""
        if not commands:
            say(f"{TOOL}: {sha} already resolved in {self.m.whole(sha)}")
            return True
        return self.in_worktree(sha, commands)

    def worktree(self, tree: str, sha: str) -> bool:
        """The ref's worktree, made when it is not there: whether it is."""
        if self.m.files.is_dir(tree):
            return True
        m = self.m
        return m.runner.run(tool_process.Command(
            ["git", "-C", m.repo, "worktree", "add", "--detach", "--quiet", tree, sha], m.env)) == 0

    def in_worktree(self, sha: str, commands: List[str]) -> bool:
        m, tree, log = self.m, os.path.join(self.m.store, "trees", sha), self.log(sha)
        if not self.worktree(tree, sha):
            return False
        started, gate = machine.monotonic(), os.path.join(m.repo, "scripts", "jvm-gate")
        status = m.runner.run(tool_process.Command(
            [gate, "slot", TOOL, "--", "bash", "-c", SESSION, TOOL, gate, tree, log, *commands], m.env))
        self.settle(sha, status, int(machine.monotonic() - started), log)
        return True

    def settle(self, sha: str, status: int, seconds: int, log: str) -> None:
        """What a finished session says, and keeps (only a session that exited 0)."""
        for line, err in session_lines(sha, status, seconds, log):
            say(line, err=err)
        if status == 0:
            self.keep(sha)

    def keep(self, sha: str) -> None:
        """A rename within one directory tree: each file appears in whole/ at once, finished."""
        m, staging = self.m, self.staging
        names = m.files.list(staging)
        filled = frozenset(filter(lambda name: nonempty(m.files, os.path.join(staging, name)), names))
        ratchet = f"ratchet-{m.ratchet_key()}"
        for move in kept_moves(names, filled, nonempty(m.files, f"{staging}/{ratchet}/ratchet-takes.tsv"), m.countries, ratchet):
            install(m.files, move, staging, m.whole(sha))

    def log(self, sha: str) -> str:
        return os.path.join(self.m.store, f"{sha}.log")

    def links(self, sha: str) -> None:
        """<out>/<sha>: links to the shared takes for reading them. The verdict reads whole/ itself: a run sharing <out>
        re-points these."""
        log = self.log(sha)
        self.m.files.make_directories(os.path.join(self.m.out, sha))
        for target, name in self.m.read_links(sha, log, self.m.files.exists(log)):
            link(self.m.files, target, name)

    def finished(self, sha: str) -> bool:
        whole, key = self.m.whole(sha), self.m.ratchet_key()
        for cc in self.m.countries:
            if not nonempty(self.m.files, f"{whole}/decisions-{cc}.jsonl"):
                say(f"{TOOL}: {sha} wrote no decisions-{cc}.jsonl", err=True)
                return False
        # no final takes is no resolve: on 2026-10-19 the ratchet died on a NoClassDefFoundError, sbt's runMain still
        # said [success], and the measure went on to NOT LANDABLE with no reason given -- so say what it died of
        if nonempty(self.m.files, f"{whole}/ratchet-{key}/ratchet-takes.tsv"):
            return True
        say(f"{TOOL}: {sha} wrote no final takes ({whole}/ratchet-{key})", err=True)
        cause = died_of(self.m.files, self.log(sha))
        lines = (f"died: {cause}" if cause else "left no exception in its log").split("\n")
        say("\n".join([f"  the ratchet {lines[0]}", *(f"    {line}" for line in lines[1:])]), err=True)
        return False


def announce(message: str) -> None:
    if message:
        say(message)


def try_lock(path: str) -> Optional[IO[str]]:
    """The file with this process holding its kernel lock, or None when another holds it."""
    f = open(path, "a")
    try:
        fcntl.flock(f, fcntl.LOCK_EX | fcntl.LOCK_NB)
        return f
    except OSError:
        f.close()
        return None


def read(files: Files, path: str) -> str:
    try:
        return files.read_text(path).strip()
    except OSError:
        return ""


def died_of(files: Files, log: str) -> str:
    """`grep -m1 -A1 <exception> log` (`first_exception` of its lines); nothing when the log cannot be read."""
    try:
        return first_exception(files.read_text(log, errors="replace").split("\n"))
    except OSError:
        return ""


def usage() -> str:
    return (__doc__ or "") + "\n"


@dataclass
class Options:
    base: str = ""
    head: str = "HEAD"
    countries: List[str] = field(default_factory=lambda: [])
    recording: str = ""
    out: str = ""
    live: bool = False


VALUED = {"--base": "base", "--head": "head", "--recording": "recording", "--out": "out"}


def word(o: Options, argv: List[str], i: int) -> int:
    arg = argv[i]
    if arg in VALUED:
        setattr(o, VALUED[arg], tool_cli.value_at(argv, i))
        return i + 1
    if arg.split("=", 1)[0] in ("--country", "--countries"):
        o.countries, i = tool_countries.flag_at(argv, i, o.countries)
        return i
    if arg == "--live-gaps":
        o.live = True
        return i
    raise tool_cli.UsageError(f"unknown argument: {arg}")


def options(argv: List[str]) -> Optional[Options]:
    o = tool_cli.read_options(Options(), argv, usage(), word)
    if o is not None and not o.base:
        raise tool_cli.UsageError("--base REF is required")
    return o


def laid_corpora(files: Files, cache: str) -> List[str]:
    """The corpus directory of every recording whose pair is laid in the cache."""
    recordings = os.path.join(cache, "recordings")
    corpora = (os.path.join(recordings, name, "pair", "test", "resources", "fixtures", "corpus")
               for name in (files.list(recordings) if files.is_dir(recordings) else []))
    return [corpus for corpus in corpora if files.exists(corpus)]


def enrichment_directories(files: Files, pair: str) -> List[str]:
    return [path for path in (os.path.join(pair, name) for name in files.list(pair) if name.startswith("enrichment-"))
            if files.is_dir(path)]


def live_env(o: Options, env: Dict[str, str]) -> None:
    if not o.live:
        return
    key = env.get("KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY") or env.get("TMDB_API_KEY") or ""
    if not key:
        raise Failed(f"--live-gaps needs TMDB_API_KEY (secrets run movies TMDB_API_KEY -- {sys.argv[0]} …)")
    env["KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY"] = key


def out_of(o: Options, m: Measure) -> str:
    """Where the run writes: the asked directory, else target/<tool>/<recording>/<base>..<head>[-live]."""
    return o.out or os.path.join(REPO, "target", TOOL, m.recording, f"{m.base}..{m.head}" + ("-live" if o.live else ""))


def store_of(live: bool, m: Measure) -> str:
    """Where takes are kept: the run's own out when they are live (they change with time), else shared per recording."""
    return m.out if live else os.path.join(m.cache, "measure-local", m.recording)


def announcement(m: Measure, live: bool) -> str:
    return (f"identity-measure-local: base {m.base}, head {m.head}, recording {m.recording}, countries "
            f"{' '.join(m.countries)}{', live gaps' if live else ''}, out {m.out}")


def measure_of(o: Options, env: Dict[str, str], runner: tool_process.Runner, files: Files) -> Measure:
    cache = cache_of(env)
    env["KINOWO_IDENTITY_CACHE"] = cache
    m = Measure(runner, env, REPO, cache, files)
    m.base, m.head = m.short(o.base), m.short(o.head)
    m.recording = chosen_recording(o.recording, laid_corpora(files, cache), cache)
    m.pair = os.path.join(cache, "recordings", m.recording, "pair", "test", "resources", "fixtures")
    if not files.is_dir(os.path.join(m.pair, "corpus")):
        raise Failed(f"recording {m.recording} has no laid pair at {m.pair}")
    m.countries = countries_in(o.countries, enrichment_directories(files, m.pair))
    live_env(o, env)
    out = out_of(o, m)
    files.make_directories(out)
    m.out = os.path.abspath(out)  # each ref's commands run from its own worktree
    m.store = store_of(o.live, m)
    files.make_directories(os.path.join(m.store, "trees"))
    say(announcement(m, o.live))
    return m


def diffs(m: Measure, judgements: str) -> bool:
    """Each country's model and final takes diffed (identity_takes_diff.py): whether every diff passed."""
    passed = True
    base, head = m.whole(m.base), m.whole(m.head)
    names = ["--judgements", judgements, "--base-name", m.base, "--head-name", m.head]
    diff = os.path.join(REPO, "scripts", "ci", "identity_takes_diff.py")
    for cc in m.countries:
        say(f"== {cc} model")
        passed &= m.runner.run(tool_process.Command(
            ["python3", diff, cc, f"{base}/decisions-{cc}.jsonl", f"{head}/decisions-{cc}.jsonl", *names], m.env)) == 0
        say(f"== {cc} final")  # both refs' final takes are there: a ref without them did not resolve
        ratchet = f"ratchet-{m.ratchet_key()}/ratchet-takes.tsv"
        passed &= m.runner.run(tool_process.Command(
            ["python3", diff, cc, f"{base}/{ratchet}", f"{head}/{ratchet}", "--final", *names], m.env)) == 0
    return passed


def classified(m: Measure, run: str, judgements: str) -> bool:
    """The verdict CI's measure prints: the moves split by the judgements (cure, right lost, new wrong, ...), from the
    two refs' takes laid out as each takes row's artifact is. Whether it found none that fails."""
    for directory, decisions, final in m.classified_links(run):
        m.files.make_directories(directory)
        os.symlink(decisions, os.path.join(directory, os.path.basename(decisions)))
        os.symlink(final, os.path.join(directory, "ratchet-takes.tsv"))
    say("")
    return m.runner.run(tool_process.Command(tool_python.isolated(
        os.path.join(REPO, "scripts", "identity_measure.py"), os.path.join(run, "classified"), "--judgements", judgements, "--countries",
        ",".join(m.countries)), m.env)) == 0


def verdict(m: Measure, run: str) -> int:
    # the head's own judgements, read from the commit: a head another run resolved has no worktree made by this one
    judgements = os.path.join(run, f"judgements-{m.head}.tsv")
    shown = m.git("show", f"{m.head}:{JUDGEMENTS}")
    if shown is None:
        raise Failed(f"no judgements at {m.head}")
    m.files.write_text(judgements, shown)
    passed = diffs(m, judgements)
    clean = classified(m, run, judgements)
    say(BLIND_SPOT)
    status, line = landing(clean, passed)
    say(line)
    return status


def measured(m: Measure) -> int:
    # this run's own: its judgements and its classified layout, which a run sharing <out> must not rewrite under it
    run = m.files.new_directory(m.out, ".run.")
    resolver = Resolver(m)
    try:
        resolve_both(m, resolver)
        return verdict(m, run)
    finally:
        resolver.close()
        m.files.remove_tree(run)


def resolve_both(m: Measure, resolver: "Resolver") -> None:
    for side, sha in (("base", m.base), ("head", m.head)):
        if not resolver.resolve(sha):
            raise Failed(f"the {side} did not resolve (log {m.out}/{sha}.log)")


def main(argv: List[str], env: Mapping[str, str]) -> int:
    tool_cli.raise_on_signals()
    try:
        o = options(argv)
    except tool_cli.UsageError as error:
        return tool_cli.usage_failed(TOOL, error)
    if o is None:
        return 0
    try:
        return measured(measure_of(o, dict(env), tool_process.SubprocessRunner(), Files.here()))
    except Failed as failure:
        print(f"{TOOL}: {failure}", file=sys.stderr)
        return 2
    except tool_cli.Interrupted as interrupted:
        return 128 + interrupted.signum


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
