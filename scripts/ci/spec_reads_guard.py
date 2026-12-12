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
from typing import Dict, Iterable, List, Protocol, Sequence, Set, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from pre_push_hook.plan import pre_push_lints as lints  # noqa: E402  (the hook's own selection, run in-process)
from pre_push_hook.plan import pre_push_units as units  # noqa: E402
REGISTRY = "scripts/hooks/lint-registry.tsv"
SPEC_SOURCE = re.compile(r"^([^/]+)/src/test/scala/(.+Spec)\.scala$")


def changed_specs(paths: Iterable[str], registered: Set[str]) -> List[str]:
    """The registered specs (`<module>:<package.Spec>`) whose own source is among `paths`, sorted."""
    named = {f"{m.group(1)}:{m.group(2)}".replace("/", ".") for m in map(SPEC_SOURCE.match, paths) if m}
    return sorted(named & registered)


# what the ENVIRONMENT opens while a spec runs (the kept sbt server's keeper, the governor's launcher): no spec's read
ENVIRONMENT = ("scripts/sbt-warm", "scripts/gov-run", "scripts/gov_run.py")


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


def in_process_selections(paths: Iterable[str], hook: str = "") -> Dict[str, Set[str]]:
    """{path: the specs `pre-push --lint-plan` selects for a push of it alone, the manifests in place}, asked of the
    hook's own Python (lints.lint_plan over the registry) instead of one hook process a path: a spec reading 400 files
    cost 400 hook starts (63-196 s, the governor's queue included); `hook` is the trace's argument, unused here."""
    with open(REGISTRY) as f:
        registry = f.read()
    return {p: set(lints.lint_plan(registry, lints.Push([p], set(units.own_code_modules([p])), True, False))) for p in paths}


def load_trace() -> Trace:
    """lint_reads_trace.py, loaded by path (SPEC_READS_TRACE_UNDER_TEST names another copy)."""
    path = os.environ.get("SPEC_READS_TRACE_UNDER_TEST") or os.path.join(HERE, "lint_reads_trace.py")
    module = types.ModuleType("lint_reads_trace")
    module.__file__ = path  # the trace finds scripts/lib beside itself
    importlib.machinery.SourceFileLoader("lint_reads_trace", path).exec_module(module)
    setattr(module, "selections", in_process_selections)  # the trace asks the hook per path: far too slow for a push
    return cast(Trace, module)


def traced(trace: Trace, specs: List[str]) -> Tuple[int, List[str]]:
    """(the trace's exit status, its `<spec>TAB<path>` misses): the trace prints them on stdout."""
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        code = trace.main(specs)
    return code, [line for line in out.getvalue().splitlines() if "\t" in line and line.split("\t")[1] not in ENVIRONMENT]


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
    said = "every read selected by its row" if code != 2 else "NOT fully checked: the trace could not see every read here"
    print(f"spec-reads: {len(specs)} spec(s) traced in {seconds:.0f} s, {said}", file=sys.stderr)
    return 0


def main(args: List[str]) -> int:
    if args[:1] == ["--specs"]:
        print("\n".join(changed_specs(args[1:], set(load_trace().registry_specs()))))
        return 0
    return guard(args, load_trace())


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
