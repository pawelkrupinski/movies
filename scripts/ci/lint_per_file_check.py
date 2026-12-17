#!/usr/bin/env python3
"""Whether a lint spec JUDGES EACH FILE ALONE -- the proof behind a lint-registry row's `@per-file` mark
(scripts/hooks/lint-registry.tsv).

WHY (the owner, 2026-11-21, landing-speed proposal 1, "make rechecks cheaper"): agentctl keeps a change's verdict when
main moved only outside what its checks read. A spec reading every script reads both sides of any two script changes,
but when it judges each file alone (NoSettingFallbackSpec: no file defaults a credential) the two sides meet in its
verdict only through a file both change -- which agentctl rechecks in full anyway -- or through the spec's own code.
The mark lets agentctl leave such a spec out of the overlap unless one side changes its code (pre-push
--per-file-lints).

HOW IT PROVES IT, by mutation: the spec is run once to see what it opens (scripts/ci/lint_reads_trace.py's access
times), then, for pairs (A, B) of files it read of one kind, run with A changed and every other file as it is:
  copy   A holds B's text: every file but A is judged as before, so the spec passes, or fails naming A alone
  empty  A is empty: the same
Every file of a kind it reads at most LONE_AT of (an allowlist, a config its rule reads) is emptied in turn too.
A spec reading across files (MetricRegistrationsUniqueSpec: B's name registered twice; a wiring spec: the script no
workflow calls any more) then fails naming B, or names no file at all: it is NOT per-file. A failure naming only A is
A's own verdict -- the spec judging A by its path (an allowlist) is still judging A alone. Every changed file is put
back as it was (a classpath copy under */target/ too, which a spec reading a test resource reads).

  lint_per_file_check.py [--classpaths FILE] [--pairs N] (--marked | SPEC ...)
      SPEC: `<module>:<package.Spec>`; --marked: every registry row with `@per-file`. Prints `<spec>TAB<verdict>TAB<why>`,
      PER-FILE or CROSS-FILE; exit 1 when a spec checked is CROSS-FILE (for --marked: its mark is wrong), 2 when one did
      not run green unchanged, or when this filesystem's atimes do not move (no read could be seen). --pairs: the
      pairs tried per spec (default 3).
Run from the root, after `scripts/sbt-warm "<module>/Test/compile"` for every module checked.
"""
import os
import subprocess
import sys
from typing import Callable, Collection, Dict, Iterable, List, Optional, Set, Tuple, TypeVar

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import lint_reads_trace as trace  # noqa: E402
from lint_reads_suggest import extension  # noqa: E402

REGISTRY = trace.REGISTRY
T = TypeVar("T")
LONE_AT = 3  # files of one kind a spec reads at most for each to be emptied in turn
BY_NAME_MAX = 40  # files opened by name emptied one at a time, at most


def marked_specs(host: trace.Host = trace.DISK) -> List[str]:
    return [r[0] for r in trace.registry_rows(host) if len(r) > 1 and "@per-file" in r[1].split()]


def _pick_pair(group: List[str], i: int) -> Tuple[str, str]:
    """The i-th (A, B) of a group of files of one kind: B in another directory than A where it can be."""
    a = group[(i * 7) % len(group)]
    b = next((x for x in group[::-1] if os.path.dirname(x) != os.path.dirname(a)), next(x for x in group if x != a))
    return a, b


def pairs(files: Iterable[str], n: int) -> List[Tuple[str, str]]:
    """Up to n (A, B) pairs of files of one kind, A and B in different directories where it can: spread over the reads."""
    by_kind = {}
    for f in sorted(files):
        by_kind.setdefault(extension(f), []).append(f)
    groups = sorted((g for g in by_kind.values() if len(g) > 1), key=len, reverse=True)
    out = []
    for i in range(n if groups else 0):
        pair = _pick_pair(groups[i % len(groups)], i)
        if pair not in out:
            out.append(pair)
    return out


def mentions(output: str, path: str) -> bool:
    return path in output or (len(os.path.basename(path)) > 3 and os.path.basename(path) in output)


def verdict_of(run: "subprocess.CompletedProcess[str]", changed: Collection[str], reads: Iterable[str]) -> Optional[str]:
    """None when the run passed or named only files it changed (their own verdicts); else why it is cross-file."""
    if trace.green(run):
        return None
    out = run.stdout + run.stderr
    others = [p for p in reads if p not in changed and mentions(out, p)]
    if others:
        return f"names {others[0]}, which it did not change"
    if not any(mentions(out, p) for p in changed):
        return "fails naming no file it changed"
    return None


def mutated(texts: Dict[str, bytes], created: Dict[str, bytes], action: Callable[[], T],
            host: trace.Host = trace.DISK) -> T:
    """action() with each path of texts holding its text and each of created written, all put back afterwards."""
    saved: Dict[str, bytes] = {}
    try:
        for p, text in texts.items():
            saved[p] = host.read_bytes(p)
            host.write_bytes(p, text)
        for p, text in created.items():
            host.write_bytes(p, text)
        return action()
    finally:
        for p, data in saved.items():
            host.write_bytes(p, data)
        for p in created:
            host.remove_if_present(p)


def twin(path: str) -> str:
    """A new path beside path, of its kind: `a/b.sh` -> `a/b-perfiletwin.sh`."""
    stem, ext = os.path.splitext(path)
    return f"{stem}-perfiletwin{ext}"


def check(spec: str, cp: str, watched: List[str], copies: Dict[str, str], n: int, host: trace.Host = trace.DISK) -> Tuple[str, str]:
    module = spec.split(":", 1)[0]
    return check_command(trace.spec_command(spec, cp), trace.SPEC_CWD.get(module), watched, copies, n, host)


Trial = Tuple[str, Dict[str, bytes], Dict[str, bytes]]   # (name, files emptied or overwritten, files created)


def _quarter_trials(files: List[str]) -> List[Trial]:
    """QUARTERS: each quarter of what it read emptied at once -- one reading across files (the script no workflow calls
    any more) names a file of another quarter."""
    return [(f"quarter {q + 1} emptied", {p: b"" for p in files[q::4]}, {}) for q in range(4) if files[q::4]]


def _by_name_trials(files: List[str], listed: Set[str]) -> List[Trial]:
    """BY NAME: each file it opens by name (outside what it lists), and each of a kind it reads few of, emptied alone."""
    by_kind: Dict[str, List[str]] = {}
    for f in files:
        by_kind.setdefault(extension(f), []).append(f)
    alone = sorted({p for p in files if os.path.dirname(p) not in listed}
                   | {p for g in by_kind.values() if len(g) <= LONE_AT for p in g})
    return [(f"{p} emptied", {p: b""}, {}) for p in alone[:BY_NAME_MAX]]


def _trials(files: List[str], listed: Set[str], text: Callable[[str], bytes], n: int) -> List[Trial]:
    """The mutations that would move another file's verdict if the spec reads across files. TWINS: every file it lists
    gets a new twin holding its text -- a spec judging files alone judges each twin as its original; one reading across
    them (a name registered twice, the exact set of a workflow's dispatchers) names the original."""
    walked = [p for p in files if os.path.dirname(p) in listed]
    twins: List[Trial] = [("twins", {}, {twin(p): text(p) for p in walked})] if walked else []
    pair_trials: List[Trial] = [(f"{a} holding {b}", {a: text(b)}, {}) for a, b in pairs(files, n)]  # PAIRS: A holding B's text
    return twins + _quarter_trials(files) + _by_name_trials(files, listed) + pair_trials


def _reader(host: trace.Host) -> Callable[[str], bytes]:
    """A file's bytes, read once."""
    content: Dict[str, bytes] = {}

    def text(p: str) -> bytes:
        if p not in content:
            content[p] = host.read_bytes(p)
        return content[p]
    return text


def _with_copies(texts: Dict[str, bytes], copies: Dict[str, str]) -> Dict[str, bytes]:
    """`texts` with each test resource's classpath copy holding its text too (a resource is read through the copy)."""
    copy_of: Dict[str, List[str]] = {}
    for c, src in copies.items():
        copy_of.setdefault(src, []).append(c)
    return {q: x for p, x in texts.items() for q in [p, *copy_of.get(p, [])]}


def _kinds(reads: Iterable[str], host: trace.Host = trace.DISK) -> List[Tuple[str, bool, bool]]:
    """(path, is a file, is a directory) of every path read."""
    return [(p, host.is_file(p), host.is_directory(p)) for p in reads]


def split_reads(kinds: List[Tuple[str, bool, bool]]) -> Tuple[List[str], Set[str]]:
    """(the files read, sorted; the directories read, a trailing slash dropped) of `_kinds`' triples."""
    return sorted(p for p, is_file, _ in kinds if is_file), {p.rstrip("/") for p, _, is_directory in kinds if is_directory}


def check_command(command: List[str], cwd: Optional[str], watched: List[str], copies: Dict[str, str], n: int,
                  host: trace.Host = trace.DISK) -> Tuple[str, str]:
    """(verdict, why) of the lint command (run from the root, or cwd) over the watched files: PER-FILE, CROSS-FILE or
    UNRUN (it fails unchanged)."""
    reads, first = trace.observe(command, watched, copies, cwd, host)
    if not trace.green(first):
        return "UNRUN", "it does not run green unchanged"
    files, directories = split_reads(_kinds(reads, host))
    if len(files) < 2:
        return "CROSS-FILE", "it reads fewer than two files: nothing to prove"
    trials = _trials(files, directories, _reader(host), n)
    run = lambda: trace.observe(command, watched, copies, cwd, host)[1]  # noqa: E731
    for name, texts, created in trials:
        why = verdict_of(mutated(_with_copies(texts, copies), created, run, host), set(texts) | set(created), files)
        if why:
            return "CROSS-FILE", f"{name}: {why}"
    return "PER-FILE", f"{len(trials)} mutations (twins, quarters, files by name, pairs): no other file's verdict moved"


def _options(args: List[str]) -> Tuple[Optional[str], int, List[str]]:
    """(--classpaths FILE or None, --pairs N, the arguments after the options)."""
    options, rest = trace.split_options(args, ("--classpaths", "--pairs"))
    return options.get("--classpaths"), int(options.get("--pairs", 3)), rest


def _check_all(specs: List[str], given: Optional[str], n: int, host: trace.Host = trace.DISK) -> int:
    """Each spec's verdict printed; the worst exit code (0 per-file, 1 cross-file, 2 unrun)."""
    cps = trace.classpaths(sorted({s.split(":", 1)[0] for s in specs}), given, host)
    files, dirs = trace.tracked(host)
    copies = trace.resource_copies(files, host)
    watched = files + dirs + list(copies)
    worst = 0
    for spec in specs:
        verdict, why = check(spec, cps[spec.split(":", 1)[0]], watched, copies, n, host)
        print(f"{spec}\t{verdict}\t{why}", flush=True)
        worst = max(worst, {"PER-FILE": 0, "CROSS-FILE": 1, "UNRUN": 2}[verdict])
    return worst


def main(args: List[str], host: trace.Host = trace.DISK) -> int:
    given, n, args = _options(args)
    specs = marked_specs(host) if args == ["--marked"] else args
    if not specs or any(":" not in s for s in specs):
        print(__doc__, file=sys.stderr)
        return 2
    why = trace.blind(trace.atime_moves(".", host))
    if why:
        print(f"lint_per_file_check: cannot see reads here: {why}; run it on the laptop (APFS)", file=sys.stderr)
        return 2
    return _check_all(specs, given, n, host)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
