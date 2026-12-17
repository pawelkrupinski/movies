#!/usr/bin/env python3
"""What each lint spec OPENS, observed: every tracked file (and directory) it reads while it runs, against what its
lint-registry row (scripts/hooks/lint-registry.tsv) selects it for -- the dynamic half of the registry's read proof
(lint-registry-test.sh holds the static half: scripts/ci/lint_registry_reads.py, the paths a spec's source names).

WHY (the owner, 2026-11-21, landing-speed proposal 1): agentctl keeps a change's verdict when main moved only outside
what its checks read, so a row must select its spec for everything the spec opens -- and for nothing more, or every two
changes share a lint (175 `@repo` rows did). A row narrower than its spec's reads is a lint that never runs before a
push; this finds it by running the spec.

HOW IT SEES A READ: the file's access time. APFS (like Linux's relatime) moves a file's atime on a read only while the
atime is not after its mtime, so before each run every tracked file, every directory holding one and every resource sbt
copied to a module's classes gets an atime long before its mtime (the mtime kept), and whatever moved afterwards was
opened -- a file read or a directory listed, by any API (Files.*, java.io, Source, a classpath resource, a shell
child). A copy under */target/scala-*/<config>-classes/ stands for the tracked resource it was copied from; a MAIN
resource read through the classpath is the production code's own reading, as its sources are (the module's unit tests
own it; a resource the spec names itself the static half holds). A stat (Files.exists) moves nothing: an existence
check is the static half's, by its literal. Each spec runs alone in its own JVM, as sbt forks it (its module's Test
classpath, the repo root as the working directory -- ForkedTests; web's in web/, as Play forks it), never in sbt, which reads every source to stamp it;
and twice, keeping only what both runs opened (an indexer or an editor moves atimes too).

  lint_reads_trace.py [--classpaths FILE] [--out TSV] (--all | SPEC ...)
      SPEC: `<module>:<package.Spec>`; --all: every registry row's spec but `-` rows. Prints `<spec>TAB<path>` for each
      file a spec opened that its row does not select (asked of `pre-push --lint-plan`, the manifests in place);
      nothing when every row covers its spec. --out keeps every observed read (`<spec>TAB<path>`, a listed directory
      with a trailing /). --classpaths: `<module>TAB<classpath>` lines (else `sbt-warm export <module>/Test/fullClasspath`).
      Exit 1 on a miss, 2 when a spec did not run green (its reads are then partial: named on stderr), or when this
      filesystem's atimes do not move on a read or a listing (probed first: a trace seeing nothing proves nothing).
  lint_reads_trace.py --suggest TSV   the reads each spec's row wants, from a kept --out: a listed directory as
      `<dir>/*` (the topmost listed), any other file by name, a module segment (`<m>/src/...`) as `*` once three or more
      modules share the rest, a source config (`*/src/<config>/scala`) likewise; `@code` for a spec that opened nothing.
Run from the root, after `scripts/sbt-warm "<module>/Test/compile"` for every module traced, and with the GitOps
manifests in place (KINOWO_GITOPS_DEST=$PWD/infra/kubernetes infra/bin/fetch-gitops) for the `@gitops` rows.
"""
import collections
import os
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from typing import Dict, List, Optional, Protocol, Set, Tuple

sys.path[:0] = [os.path.dirname(os.path.abspath(__file__)), os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib")]
import ci_machine  # noqa: E402
from governor.tool_pool import governed_workers  # noqa: E402  (THE GOVERNED FAN-OUT: the hook runs under a governor ticket)
from lint_reads_suggest import ancestors, suggest  # noqa: E402

OLD_NS = 946684800 * 10**9  # 2000-01-01: before every mtime, so the next read moves the atime
HOOK = "scripts/hooks/pre-push"
REGISTRY = "scripts/hooks/lint-registry.tsv"
JAVA_OPTIONS = ["-Djava.awt.headless=true", "-Duser.language=en", "-Duser.country=US", "-Xmx2g"]


class Host(Protocol):
    """What the trace asks of the checkout, the filesystem and the processes it runs: `DiskHost` answers from them, a unit
    test's from a table. Every method one effect, no decision beyond "it could not be read"."""

    def git_files(self) -> str: ...

    def is_file(self, path: str) -> bool: ...

    def is_directory(self, path: str) -> bool: ...

    def list_directory(self, directory: str) -> List[str]: ...

    def age(self, path: str) -> None: ...

    def moved(self, path: str) -> bool: ...

    def run(self, command: List[str], cwd: Optional[str]) -> "subprocess.CompletedProcess[str]": ...

    def probe_atimes(self, root: str) -> Tuple[bool, bool]: ...

    def read_lines(self, path: str) -> List[str]: ...

    def write_text(self, path: str, text: str) -> None: ...

    def read_bytes(self, path: str) -> bytes: ...

    def write_bytes(self, path: str, data: bytes) -> None: ...

    def remove_if_present(self, path: str) -> None: ...

    def sbt_export(self, modules: List[str]) -> "subprocess.CompletedProcess[str]": ...


class DiskHost:
    def git_files(self) -> str:
        return ci_machine.run(["git", "ls-files", "-z"], capture_output=True, check=True).stdout

    def is_file(self, path: str) -> bool:
        return ci_machine.is_file(path)

    def is_directory(self, path: str) -> bool:
        return ci_machine.is_directory(path)

    def list_directory(self, directory: str) -> List[str]:
        return ci_machine.list_directory(directory) if ci_machine.is_directory(directory) else []

    def age(self, path: str) -> None:
        """`path`'s atime before every mtime (its mtime kept), so the next read moves it; an unreadable path is skipped."""
        try:
            ci_machine.set_access_time_ns(path, OLD_NS)
        except OSError:
            pass

    def moved(self, path: str) -> bool:
        """Whether path's atime left OLD_NS, where it was aged: a read since. Never "at or after the clock read before the
        command": Linux stamps a file with its coarse clock, a tick behind time.time_ns(), so a read right after that
        reading can carry an earlier atime (ci-runner's ext4, 2026-11-22: both reading cases saw no read). An unreadable
        path was not read."""
        try:
            return ci_machine.times_ns(path)[0] > OLD_NS
        except OSError:
            return False

    def run(self, command: List[str], cwd: Optional[str]) -> "subprocess.CompletedProcess[str]":
        return ci_machine.run(command, cwd=cwd, capture_output=True)

    def probe_atimes(self, root: str) -> Tuple[bool, bool]:
        """(a file read moves its atime, a directory listed moves its atime) on root's filesystem: a probe file and directory
        made there, aged, read and listed by a child process, then removed. A filesystem mounted noatime (or a read-only or
        bind mount that keeps atimes, CI's Linux container, 2026-11-21) moves neither, or only the file's."""
        probe = ci_machine.make_scratch_directory(".atime-probe-", root)
        try:
            return self.probe_in(probe)
        finally:
            ci_machine.remove_tree(probe)

    def probe_in(self, probe: str) -> Tuple[bool, bool]:
        inner, entry = os.path.join(probe, "d"), os.path.join(probe, "f")
        ci_machine.make_directory(inner)
        self.write_text(os.path.join(inner, "x"), "x\n")
        self.write_text(entry, "x\n")
        self.age(inner)
        self.age(entry)
        ci_machine.run(["sh", "-c", 'cat "$1" > /dev/null; ls "$2" > /dev/null', "_", entry, inner], check=True)
        return self.moved(entry), self.moved(inner)

    def read_lines(self, path: str) -> List[str]:
        return list(ci_machine.lines(path))

    def write_text(self, path: str, text: str) -> None:
        ci_machine.write_text(path, text)

    def read_bytes(self, path: str) -> bytes:
        return ci_machine.read_bytes(path)

    def write_bytes(self, path: str, data: bytes) -> None:
        ci_machine.write_bytes(path, data)

    def remove_if_present(self, path: str) -> None:
        ci_machine.remove_if_present(path)

    def sbt_export(self, modules: List[str]) -> "subprocess.CompletedProcess[str]":
        return ci_machine.run(["scripts/sbt-warm", *[f"export {m}/Test/fullClasspath" for m in modules]], capture_output=True)


DISK: Host = DiskHost()  # what each function uses unless handed another


def tracked(host: Host = DISK):
    """The tracked files on disk and every directory above one (a walk lists `worker/src/main/scala`, which holds only
    directories) -- but the root: ModuleSources' `*/src/*/scala` lists it to find the modules, and a row's
    `*/src/main/scala/*` already reads a new module's tree."""
    files = [p for p in host.git_files().split("\0") if p and host.is_file(p)]
    return files, sorted({a for p in files for a in ancestors(p)})


def _resources_by_module(files: List[str]) -> Dict[str, List[Tuple[str, str, str]]]:
    """{module: [(config, path relative to its resources, tracked path)]} of every `<m>/src/<config>/resources/<rel>`."""
    by_module: Dict[str, List[Tuple[str, str, str]]] = collections.defaultdict(list)
    for p in files:
        parts = p.split("/")
        if len(parts) > 4 and parts[1] == "src" and parts[3] == "resources":
            by_module[parts[0]].append((parts[2], "/".join(parts[4:]), p))
    return by_module


def _scala_targets(module: str, host: Host) -> List[str]:
    return [d for d in host.list_directory(os.path.join(module, "target")) if d.startswith("scala-")]


def resource_copies(files: List[str], host: Host = DISK) -> Dict[str, str]:
    """{copy under target/: the tracked resource sbt copied there}: `<m>/src/<config>/resources/<rel>` is served from
    `<m>/target/scala-*/<classes>/<rel>` (main: classes, else <config>-classes)."""
    candidates = {os.path.join(module, "target", scala, "classes" if config == "main" else f"{config}-classes", rel): path
                  for module, rows in _resources_by_module(files).items()
                  for scala in _scala_targets(module, host)
                  for config, rel, path in rows}
    return {copy: path for copy, path in candidates.items() if host.is_file(copy)}


def is_main_copy(path: str) -> bool:
    """Whether path is sbt's copy of a module's src/main/resources file: <m>/target/scala-*/classes/..."""
    parts = path.split("/")
    return len(parts) > 3 and parts[1] == "target" and parts[2].startswith("scala-") and parts[3] == "classes"


def atime_moves(root: str = ".", host: Host = DISK) -> Tuple[bool, bool]:
    """(a file read moves its atime, a directory listed moves its atime) on root's filesystem (`Host.probe_atimes`)."""
    return host.probe_atimes(root)


def blind(moves: Tuple[bool, bool]) -> Optional[str]:
    """Why reads cannot be seen here, or None: a trace on a filesystem whose atimes do not move would see no read and
    report every row whole -- a false proof -- so the tools refuse instead."""
    files, dirs = moves
    if not files:
        return "a file read does not move its atime on this filesystem (noatime, or a mount that keeps atimes)"
    if not dirs:
        return "a directory listed does not move its atime on this filesystem: a walk's directories go unseen"
    return None


def observe(command: List[str], watched: List[str], copies: Dict[str, str], cwd: Optional[str] = None,
            host: Host = DISK) -> Tuple[List[str], "subprocess.CompletedProcess[str]"]:
    """(what command opened of watched, its completed process): every watched path aged, the command run, the moved
    ones read back -- class files and main resources served through the classpath left out."""
    for p in watched:
        host.age(p)
    run = host.run(command, cwd)
    seen = [p for p in watched if host.moved(p)]
    return sorted({copies.get(p, p) for p in seen if not p.endswith(".class") and not is_main_copy(p)}), run


# the working directory of a module's forked specs: the repo root (ForkedTests), but web's, which Play forks in web/
SPEC_CWD = {"web": "web"}


def spec_command(spec: str, classpath: str) -> List[str]:
    return ["java", *JAVA_OPTIONS, "-cp", classpath, "org.scalatest.tools.Runner", "-oW", "-s", spec.split(":", 1)[1]]


def green(run: "subprocess.CompletedProcess[str]") -> bool:
    return run.returncode == 0 and "*** RUN ABORTED ***" not in run.stdout and "Suites: completed 0" not in run.stdout


def classpath_lines(lines: List[str]) -> Dict[str, str]:
    """{module: classpath} of the `<module>TAB<classpath>` lines."""
    return dict(line.rstrip("\n").split("\t", 1) for line in lines if "\t" in line)


def _given_classpaths(path: Optional[str], host: Host) -> Dict[str, str]:
    """The `<module>TAB<classpath>` lines of `--classpaths`."""
    return classpath_lines(host.read_lines(path)) if path else {}


def exported_classpaths(missing: List[str], returncode: int, stdout: str) -> Optional[Dict[str, str]]:
    """{module: Test classpath} of an sbt-warm export of `missing`'s, in order; None unless it gave one each."""
    cps = [line for line in (x.replace("\x1b[0J", "") for x in stdout.splitlines()) if line.startswith("/") and ":" in line]
    return dict(zip(missing, cps)) if returncode == 0 and len(cps) == len(missing) else None


def _exported_classpaths(missing: List[str], host: Host) -> Dict[str, str]:
    """The Test classpaths of `missing` modules, from one sbt-warm export; exits where it could not."""
    run = host.sbt_export(missing)
    found = exported_classpaths(missing, run.returncode, run.stdout)
    if found is None:
        sys.exit(f"lint_reads_trace: could not export the classpaths of {' '.join(missing)}")
    return found


def classpaths(modules: List[str], given: Optional[str], host: Host = DISK) -> Dict[str, str]:
    found = _given_classpaths(given, host)
    missing = [m for m in modules if m not in found]
    if missing:
        found.update(_exported_classpaths(missing, host))
    return found


def selections(paths: List[str], hook: str = HOOK) -> Dict[str, Set[str]]:
    """{path: the specs `pre-push --lint-plan` selects for a push of it alone}, the manifests in place, 8 at a time."""
    def one(path: str) -> Set[str]:
        run = ci_machine.run([hook, "--lint-plan"], input_text=path + "\n", capture_output=True,
                             extra_env={"PREPUSH_GITOPS": "1"})
        return set(run.stdout.split())
    with governed_workers("lint-plan", 8) as width, ThreadPoolExecutor(max_workers=width) as pool:
        return dict(zip(paths, pool.map(one, paths)))


def misses(observed: Dict[str, List[str]], hook: str = HOOK) -> List[str]:
    """`<spec>TAB<file>` for every file a spec opened that its row does not select (directories: --suggest's)."""
    return unselected(observed, selections(files_read(observed), hook))


def files_read(observed: Dict[str, List[str]]) -> List[str]:
    return sorted({p for reads in observed.values() for p in reads if not p.endswith("/")})


def unselected(observed: Dict[str, List[str]], selection: Dict[str, Set[str]]) -> List[str]:
    """`<spec>TAB<file>` of each read of `observed` whose file `selection` (file -> its specs) gives not to that spec."""
    return [f"{spec}\t{p}" for spec, reads in observed.items() for p in reads if not p.endswith("/") and spec not in selection[p]]


def rows_of(lines: List[str]) -> List[List[str]]:
    """The registry's rows (blank and comment lines left out), split into columns."""
    return [l.split("\t") for l in lines if l.strip() and not l.startswith("#")]


def registry_rows(host: Host = DISK) -> List[List[str]]:
    """The lint registry's rows, split into columns."""
    return rows_of([line.rstrip("\n") for line in host.read_lines(REGISTRY)])


def registry_specs(host: Host = DISK) -> List[str]:
    return [r[0] for r in registry_rows(host) if len(r) > 1 and r[1].split() != ["-"]]


def read_observed(path: str, host: Host = DISK) -> Dict[str, List[str]]:
    observed: Dict[str, List[str]] = collections.defaultdict(list)
    for line in host.read_lines(path):
        spec, _, read = line.rstrip("\n").partition("\t")
        if read:
            observed[spec].append(read)
        else:
            observed.setdefault(spec, [])
    return observed


def split_options(args: List[str], names: Tuple[str, ...]) -> Tuple[Dict[str, str], List[str]]:
    """({name: its last value} of the leading `--name value` options among `names`, the arguments after them)."""
    options: Dict[str, str] = {}
    while args[:1] and args[0] in names and len(args) > 1:
        options[args[0]] = args[1]
        args = args[2:]
    return options, args


def _options(args: List[str]) -> Tuple[Optional[str], Optional[str], List[str]]:
    """(--classpaths file, --out file, the rest) of the arguments."""
    options, rest = split_options(args, ("--classpaths", "--out"))
    return options.get("--classpaths"), options.get("--out"), rest


def _trace_spec(spec: str, classpath: str, watched: List[str], copies: Dict[str, str],
                host: Host = DISK) -> Tuple[List[str], bool]:
    """(what both of two runs of `spec` opened, whether both ran green)."""
    runs = [observe(spec_command(spec, classpath), watched, copies, SPEC_CWD.get(spec.split(":", 1)[0]), host)
            for _ in range(2)]
    green_both = all(green(run) for _, run in runs)
    if not green_both:
        print(f"lint_reads_trace: {spec} did not run green; its reads are partial:\n{runs[0][1].stdout[-2000:]}",
              file=sys.stderr)
    both = set(runs[0][0]) & set(runs[1][0])
    return marked_directories({p: host.is_directory(p) for p in both}), green_both


def marked_directories(is_directory: Dict[str, bool]) -> List[str]:
    """The paths sorted, a directory's with a trailing slash."""
    return sorted(p + "/" if directory else p for p, directory in is_directory.items())


def observed_text(observed: Dict[str, List[str]]) -> str:
    """`<spec>TAB<path>` a line for every read, then `<spec>TAB` for each spec that read nothing."""
    return ("".join(f"{spec}\t{p}\n" for spec, reads in observed.items() for p in reads)
            + "".join(f"{spec}\t\n" for spec, reads in observed.items() if not reads))


def _trace_all(specs: List[str], cps: Dict[str, str], host: Host = DISK) -> Tuple[Dict[str, List[str]], List[str]]:
    """({spec: what it opened}, the specs that did not run green)."""
    files, dirs = tracked(host)
    copies = resource_copies(files, host)
    watched = files + dirs + list(copies)
    observed: Dict[str, List[str]] = {}
    broken: List[str] = []
    for spec in specs:
        observed[spec], green_both = _trace_spec(spec, cps[spec.split(":", 1)[0]], watched, copies, host)
        if not green_both:
            broken.append(spec)
        print(f"traced {spec}: {len(observed[spec])} reads", file=sys.stderr)
    return observed, broken


def _suggest_command(path: str, host: Host = DISK) -> int:
    for spec, reads in sorted(suggest(read_observed(path, host), tracked(host)[0]).items()):
        print(f"{spec}\t{' '.join(reads)}")
    return 0


def _usable(specs: List[str], host: Host = DISK) -> int:
    """0 when `specs` can be traced here; else 2, having said why."""
    if not specs or any(":" not in s for s in specs):
        print(__doc__, file=sys.stderr)
        return 2
    why = blind(atime_moves(".", host))
    if why:
        print(f"lint_reads_trace: cannot trace here: {why}; run it on the laptop (APFS)", file=sys.stderr)
    return 2 if why else 0


def main(args: List[str], host: Host = DISK) -> int:
    if args[:1] == ["--suggest"] and len(args) == 2:
        return _suggest_command(args[1], host)
    given, out_path, args = _options(args)
    specs = registry_specs(host) if args == ["--all"] else args
    if _usable(specs, host):
        return 2
    observed, broken = _trace_all(specs, classpaths(sorted({s.split(":", 1)[0] for s in specs}), given, host), host)
    if out_path:
        host.write_text(out_path, observed_text(observed))
    found = misses(observed)
    for line in found:
        print(line)
    return 2 if broken else 1 if found else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
