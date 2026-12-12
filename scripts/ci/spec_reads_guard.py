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
Run from the root, after the spec's module has compiled (the hook's sbt run); the trace is lint_reads_trace.py's."""
import contextlib
import importlib.machinery
import types
import io
import os
import re
import sys
import time
from typing import Iterable, List, Protocol, Sequence, Set, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
REGISTRY = "scripts/hooks/lint-registry.tsv"
SPEC_SOURCE = re.compile(r"^([^/]+)/src/test/scala/(.+Spec)\.scala$")


def changed_specs(paths: Iterable[str], registered: Set[str]) -> List[str]:
    """The registered specs (`<module>:<package.Spec>`) whose own source is among `paths`, sorted."""
    named = {f"{m.group(1)}:{m.group(2)}".replace("/", ".") for m in map(SPEC_SOURCE.match, paths) if m}
    return sorted(named & registered)


class Trace(Protocol):
    """lint_reads_trace.py: its registry and its run of specs (misses on stdout, exit 1 a miss, 2 could not trace)."""
    def registry_specs(self) -> List[str]: ...
    def main(self, specs: List[str]) -> int: ...


def miss_lines(misses: Iterable[str]) -> List[str]:
    """One said line for each `<spec>TAB<path>` miss: the path, the row to fix."""
    out: List[str] = []
    for miss in misses:
        spec, _, path = miss.partition("\t")
        out.append(f"{spec} opens {path} when it runs, which its lint-registry row does not select: add the path (or its "
                   f"glob) to the row of {spec} in {REGISTRY}")
    return out


def load_trace() -> Trace:
    """lint_reads_trace.py, loaded by path (SPEC_READS_TRACE_UNDER_TEST names another copy)."""
    path = os.environ.get("SPEC_READS_TRACE_UNDER_TEST") or os.path.join(HERE, "lint_reads_trace.py")
    module = types.ModuleType("lint_reads_trace")
    module.__file__ = path  # the trace finds scripts/lib beside itself
    importlib.machinery.SourceFileLoader("lint_reads_trace", path).exec_module(module)
    return cast(Trace, module)


def traced(trace: Trace, specs: List[str]) -> Tuple[int, List[str]]:
    """(the trace's exit status, its `<spec>TAB<path>` misses): the trace prints them on stdout."""
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        code = trace.main(specs)
    return code, [line for line in out.getvalue().splitlines() if "\t" in line]


def guard(paths: Sequence[str], trace: Trace) -> int:
    specs = changed_specs(paths, set(trace.registry_specs()))
    if not specs:
        return 0
    started = time.monotonic()
    code, misses = traced(trace, specs)
    for line in miss_lines(misses):
        print(line, file=sys.stderr)
    seconds = time.monotonic() - started
    if misses:
        print(f"spec-reads: {len(misses)} unselected read(s) in {len(specs)} spec(s), {seconds:.0f} s", file=sys.stderr)
        return 1
    said = "every read selected by its row" if code == 0 else "NOT fully checked: the trace could not see every read here"
    print(f"spec-reads: {len(specs)} spec(s) traced in {seconds:.0f} s, {said}", file=sys.stderr)
    return 0


def main(args: List[str]) -> int:
    if args[:1] == ["--specs"]:
        print("\n".join(changed_specs(args[1:], set(load_trace().registry_specs()))))
        return 0
    return guard(args, load_trace())


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
