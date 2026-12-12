#!/usr/bin/env python3
# Purpose: Pre-push guard: trace what each registered lint spec whose source a push changes really opens, and refuse a repo path its lint-registry row does not select
"""THE SPEC READS GUARD (lane spec-reads-guard, 2026-12-12; the selector audit's proposal): scripts/ci/lint_registry_reads.py
reads a spec's string literals, so a path built at RUN time (TicketsolveClientSpec naming a host folder, a logback-test.xml
the logger opens) escaped it, and the 50-minute full trace (scripts/ci/lint_reads_trace.py --all) found 8 hosts and a
resource its rows missed. This runs that trace for ONLY the registered specs a push changes the source of (a spec's
`<module>/src/test/scala/<package>/<Spec>.scala`; a row of `-` is never traced): ~10-20 s a spec, none when no registered spec
changed. A path it opens that its row does not select is named with the row to fix.

  spec_reads_guard.py PATH...     the pushed paths; exit 0 when every changed spec's row covers its reads (or none changed, or
                                  this machine cannot trace: said), 1 on a miss.
  spec_reads_guard.py --specs PATH...   the registered specs those paths change, `<module>:<package.Spec>` a line (no trace)
Run from the root, after the spec's module has compiled (the hook's sbt run); the trace is lint_reads_trace.py's.

ISOLATED (the coordinator, 2026-12-12): an access-time trace in the checkout would blame the spec for what any concurrent
step of the hook (lints, script tests, other sbt work) opened, and a "rerun when idle" is a rerun to green. So the spec
runs in a CLONE of the tracked tree (scripts/ci/spec_reads_isolation.py: copy-on-write, ~6 s, own inodes) with the test
resources of the clone ahead of the classpath's own: only the spec's process can move an atime there."""
import contextlib
import hashlib
import importlib.machinery
import types
import io
import os
import re
import sys
from typing import Callable, Dict, Iterable, List, Optional, Protocol, Sequence, Set, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from pre_push_hook.plan import pre_push_lints as lints  # noqa: E402  (the hook's own selection, run in-process)
from pre_push_hook.plan import pre_push_units as units  # noqa: E402
from seams.tool_clock import SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import spec_reads_isolation as isolation  # noqa: E402
REGISTRY = "scripts/hooks/lint-registry.tsv"
# what resolves a module's Test classpath: the build's own definition files
BUILD_FILE = re.compile(r"^(build\.sbt|project/[^/]+\.(sbt|scala|properties))$")
ROOT_MARK = "{ROOT}"
CLASSPATH_CACHE = "~/.cache/kinowo-spec-reads"
SPEC_SOURCE = re.compile(r"^([^/]+)/src/test/scala/(.+Spec)\.scala$")


def changed_specs(paths: Iterable[str], registered: Set[str]) -> List[str]:
    """The registered specs (`<module>:<package.Spec>`) whose own source is among `paths`, sorted."""
    named = {f"{m.group(1)}:{m.group(2)}".replace("/", ".") for m in map(SPEC_SOURCE.match, paths) if m}
    return sorted(named & registered)


# what the ENVIRONMENT opens while a spec runs (the kept sbt server's keeper, the governor's launcher): no spec's read
ENVIRONMENT = ("scripts/sbt-warm", "scripts/gov-run", "scripts/gov_run.py")


class Clone(Protocol):
    """isolation.TreeClone: the isolated tree's doing."""
    def available(self) -> bool: ...
    def tracked(self, root: str) -> List[str]: ...
    def scratch(self, root: str) -> str: ...
    def copy(self, root: str, dest: str, files: List[str]) -> str: ...
    def enter(self, path: str) -> str: ...
    def remove(self, path: str) -> None: ...


class Trace(Protocol):
    """lint_reads_trace.py: its registry, its Test classpaths and its run of specs (misses on stdout, exit 1 a miss, 2
    could not trace)."""
    def registry_specs(self) -> List[str]: ...
    def classpaths(self, modules: List[str], given: Optional[str]) -> Dict[str, str]: ...
    def main(self, args: List[str]) -> int: ...


def miss_lines(misses: Iterable[str]) -> List[str]:
    """One said line for each `<spec>TAB<path>` miss: the path, the row to fix."""
    out: List[str] = []
    for miss in misses:
        spec, _, path = miss.partition("\t")
        out.append(f"{spec} opens {path} when it runs, which its lint-registry row does not select: add the path (or its "
                   f"glob) to the row of {spec} in {REGISTRY}")
    return out


def in_process_selections(registry: str, paths: Iterable[str]) -> Dict[str, Set[str]]:
    """{path: the specs `pre-push --lint-plan` selects for a push of it alone, the manifests in place}, asked of the
    hook's own Python (lints.lint_plan over the registry's text) instead of one hook process a path: a spec reading 400
    files cost 400 hook starts (63-196 s, the governor's queue included)."""
    return {p: set(lints.lint_plan(registry, lints.Push([p], set(units.own_code_modules([p])), True, False))) for p in paths}


def load_trace(path: str, registry: str) -> Trace:
    """lint_reads_trace.py at `path`, its per-path hook questions answered in-process from the registry's text."""
    module = types.ModuleType("lint_reads_trace")
    module.__file__ = path  # the trace finds scripts/lib beside itself
    importlib.machinery.SourceFileLoader("lint_reads_trace", path).exec_module(module)
    setattr(module, "selections", lambda paths, _hook="": in_process_selections(registry, paths))
    return cast(Trace, module)


def traced(trace: Trace, specs: List[str]) -> Tuple[int, List[str]]:
    """(the trace's exit status, its `<spec>TAB<path>` misses): the trace prints them on stdout."""
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        code = trace.main(specs)
    return code, [line for line in out.getvalue().splitlines() if "\t" in line and line.split("\t")[1] not in ENVIRONMENT]


def verdict(specs: int, misses: List[str], code: int, seconds: float) -> Tuple[int, str]:
    """(exit status, what to say) of a trace of `specs` specs that took `seconds`, found `misses` and exited `code`."""
    if misses:
        return 1, "\n".join([*miss_lines(misses), f"spec-reads: {len(misses)} unselected read(s) in {specs} spec(s), {seconds:.0f} s"])
    if code == 2:
        return 0, (f"spec-reads: SKIPPED {specs} spec(s): this machine cannot trace them (no clonefile, or atimes that do not "
                   "move; Linux CI): never a refusal, and the local precheck on macOS still runs the guard")
    return 0, f"spec-reads: {specs} spec(s) traced in {seconds:.0f} s, every read selected by its row"


def test_resource_dirs(tracked: Iterable[str]) -> List[str]:
    """The `<module>/src/<config>/resources` directories of the tracked files, every config but main (a main resource is
    the production code's own reading, never a spec's)."""
    dirs = {"/".join(p.split("/")[:4]) for p in tracked if len(p.split("/")) > 4 and p.split("/")[1:2] == ["src"]
            and p.split("/")[3] == "resources" and p.split("/")[2] != "main"}
    return sorted(dirs)


def in_clone(classpath: str, dest: str, resource_dirs: Iterable[str]) -> str:
    """`classpath` with the clone's test resource directories ahead of it, so a resource is served from (and read at) the
    clone's inode, never the checkout's."""
    return ":".join([*(os.path.join(dest, d) for d in resource_dirs), classpath])


def classpath_text(classpaths: Dict[str, str], dest: str, resource_dirs: Iterable[str]) -> str:
    """The `<module>TAB<classpath>` lines the trace takes with --classpaths, each ahead-of-it in the clone."""
    dirs = list(resource_dirs)
    return "".join(f"{m}\t{in_clone(cp, dest, [d for d in dirs if d.startswith(m + '/')])}\n" for m, cp in classpaths.items())


def build_key(tracked: Iterable[str], root: str, files: Files) -> str:
    """The digest of the build's definition files (what fixes every module's Test classpath), named by path."""
    digest = hashlib.sha256()
    for path in sorted(p for p in tracked if BUILD_FILE.match(p)):
        digest.update(path.encode() + b"\0" + files.read_bytes(os.path.join(root, path)))
    return digest.hexdigest()[:20]


def cached_classpaths(trace: Trace, modules: List[str], root: str, key: str, files: Files, cache: str) -> Dict[str, str]:
    """{module: Test classpath}, each kept under the build's `key` with this checkout's path as ROOT_MARK (the sbt export
    that asked a warm server for them cost 4-21 s a landing, 2026-12-12): a kept one serves another checkout of the same
    build, and only while every entry of it exists here; the rest are asked of the trace and kept."""
    found: Dict[str, str] = {}
    for module in modules:
        kept = files.read_text_or(f"{cache}/{key}-{module}.cp", "").replace(ROOT_MARK, root)
        if kept and all(files.exists(entry) for entry in kept.split(":")):
            found[module] = kept
    asked = trace.classpaths([m for m in modules if m not in found], None) if len(found) < len(modules) else {}
    for module, classpath in asked.items():
        files.write_text(f"{cache}/{key}-{module}.cp", classpath.replace(root, ROOT_MARK))
    return {**found, **asked}


def trace_in_clone(trace: Trace, specs: List[str], root: str, clone: Clone, files: Files, cache: str) -> Tuple[int, List[str]]:
    """The specs traced in a clone of the tree, made, entered and removed here; (2, []) with `cannot` said when the clone
    cannot be made."""
    if not clone.available():
        return 2, []
    tracked = clone.tracked(root)
    dest = clone.scratch(root)
    try:
        failed = clone.copy(root, dest, tracked)
        if failed:
            return 2, []
        classpaths = cached_classpaths(trace, sorted({s.split(":", 1)[0] for s in specs}), root, build_key(tracked, root, files),
                                       files, cache)
        listing = f"{dest}/classpaths.tsv"
        files.write_text(listing, classpath_text(classpaths, dest, test_resource_dirs(tracked)))
        left = clone.enter(dest)
        try:
            return traced(trace, ["--classpaths", listing, *specs])
        finally:
            clone.enter(left)
    finally:
        clone.remove(dest)


def guard(paths: Sequence[str], trace: Trace, run: Callable[[List[str]], Tuple[int, List[str]]], clock: Callable[[], float],
          say: Callable[[str], object]) -> int:
    specs = changed_specs(paths, set(trace.registry_specs()))
    if not specs:
        return 0
    started = clock()
    code, misses = run(specs)
    status, text = verdict(len(specs), misses, code, clock() - started)
    say(text + "\n")
    return status


def main(args: List[str]) -> int:
    """The composition root: the registry's text, the trace beside this file, the real clone, clock and files."""
    clock, files, root = SystemClock(), Files.here(), os.getcwd()
    trace = load_trace(os.path.join(HERE, "lint_reads_trace.py"), files.read_text(REGISTRY))
    if args[:1] == ["--specs"]:
        print("\n".join(changed_specs(args[1:], set(trace.registry_specs()))))
        return 0
    clone = isolation.TreeClone()
    return guard(args, trace, lambda specs: trace_in_clone(trace, specs, root, clone, files, os.path.expanduser(CLASSPATH_CACHE)), clock.monotonic, sys.stderr.write)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
