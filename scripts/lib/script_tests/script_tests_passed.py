"""A SELF-TEST ALREADY PASSED ON THESE INPUTS IS NOT RUN AGAIN (scripts/run-script-tests, --changed only). One change
was tested several times over on the same bytes -- by hand, by the landing check's precheck, by the pre-push hook --
and `agentctl land` reruns the hook after a rebase that moved nothing a selected test reads.

THE KEY of a test is its INPUTS and the toolchain: every file whose change could select it (its own file and tool, every
file it names, every glob it declares it reads, what it names in its code one step further, and all any of those source
or import -- script_tests_changed's own rules, so the cache trusts nothing --changed does not already), the runner and
vendor/, each by content, plus the versions of the tools tests run. Content-keyed, so one store serves every worktree.

ONLY A PASS is written, after the run, and only when the test's key is still the one it started with. A full run (no
--changed: CI's, the nightly's) and --stress read and write nothing. RUN_SCRIPT_TESTS_PASS_CACHE=0 turns it off."""
from __future__ import annotations

import contextlib
import hashlib
import os
from dataclasses import dataclass
from typing import Callable, Dict, Iterable, List, Protocol, Sequence, Set, Tuple

from seams.tool_files import Files
from script_tests.select import script_tests_changed as changes
from script_tests.select.script_tests_found import declared_reads, glob_matches

# what every test's verdict rests on, whatever it names: the runner and the vendored library
COMMON = ("scripts/run-script-tests", "scripts/lib/script_tests/*", "scripts/lib/processes/*", "scripts/stall_watch.py",
          "vendor/*")
PROBES = (("python3", "--version"), ("bash", "--version"), ("shellcheck", "--version"), ("git", "--version"),
          ("jq", "--version"), ("node", "--version"), ("actionlint", "-version"), ("uname", "-sm"))
KEPT_SECONDS = 14 * 24 * 3600

Capture = Callable[[Sequence[str]], Tuple[int, str]]


def toolchain(capture: Capture) -> str:
    """The versions of the tools the tests run, as the PATH finds them; a missing one says so."""
    said: List[str] = []
    for argv in PROBES:
        try:
            code, out = capture(argv)
        except OSError:
            code, out = 127, ""
        said.append(f"{' '.join(argv)}: {out.strip() if code == 0 else 'absent'}")
    return "\n".join(said)


def repo_paths(git: changes.Git) -> List[str]:
    """Every file of the checkout, tracked or new."""
    listed = git(["ls-files"])[1].splitlines()
    listed += git(["ls-files", "--others", "--exclude-standard"])[1].splitlines()
    return changes.sorted_unique(listed)


class Inputs:
    """The files each test's verdict can depend on."""

    def __init__(self, files: Files, root: str, paths: Sequence[str], derived: changes.Derived,
                 tests: Sequence[str]) -> None:
        self.files, self.root, self.derived = files, root, derived
        self.globs = declared_reads(files, root, tests)
        self.named: Dict[str, List[str]] = {}
        self.beside: Dict[Tuple[str, str], List[str]] = {}
        self.read_as: List[Tuple[str, str]] = []
        for path in paths:
            name = changes.name_key(path)
            if name:
                self.named.setdefault(name, []).append(path)
            self.beside.setdefault(tool_key(path), []).append(path)
            self.read_as += [(seen, path) for seen in changes.as_read(files, root, [path])]
        self.common = {path for seen, path in self.read_as if any(glob_matches(seen, g) for g in COMMON)}

    def of(self, test: str) -> Set[str]:
        text = "\n".join(changes.lines_of(self.files, os.path.join(self.root, test)))
        seeds = {test, *self.beside.get(tool_key(test), ()), *self.derived.reads(test)}
        seeds.update(p for name in changes.names_in(text) for p in self.named.get(name, ()))
        globs = self.globs.get(test, [])
        seeds.update(path for seen, path in self.read_as if any(glob_matches(seen, g) for g in globs))
        seen: Set[str] = set()
        for seed in seeds:
            if seed not in seen:
                self.derived.with_sources(seed, seen)
        return seen | self.common


def tool_key(path: str) -> Tuple[str, str]:
    return changes.dir_of(path), changes.stem(path.rsplit("/", 1)[-1])


class Keys:
    """A test's key over the files as they are when asked (each read once a Keys)."""

    def __init__(self, files: Files, root: str, inputs: Inputs) -> None:
        self.files, self.root, self.inputs = files, root, inputs
        self.digests: Dict[str, str] = {}

    def digest(self, path: str) -> str:
        if path not in self.digests:
            try:
                data = self.files.read_bytes(os.path.join(self.root, path))
                self.digests[path] = hashlib.sha256(data).hexdigest()
            except OSError:
                self.digests[path] = "absent"
        return self.digests[path]

    def of(self, test: str, stamp: str) -> str:
        rows = [stamp, test, *(f"{p}\t{self.digest(p)}" for p in sorted(self.inputs.of(test)))]
        return hashlib.sha256("\n".join(rows).encode()).hexdigest()


class Passed:
    """The store: a file a key that passed, named by it, holding the test's path."""

    def __init__(self, files: Files, directory: str) -> None:
        self.files, self.directory = files, directory

    def has(self, key: str) -> bool:
        return self.files.is_file(os.path.join(self.directory, key))

    def add(self, key: str, test: str) -> None:
        with contextlib.suppress(OSError):  # a store that cannot be written costs a rerun, never a run
            self.files.replace_text(os.path.join(self.directory, key), test + "\n")

    def prune(self, now: float) -> None:
        with contextlib.suppress(OSError):
            for name in self.files.list(self.directory):
                path = os.path.join(self.directory, name)
                if now - self.files.mtime(path) > KEPT_SECONDS:
                    self.files.remove(path)


class Memory(Protocol):
    """What a run asks of the record: which of the tests still need running, and the note of those that passed."""

    def unpassed(self, tests: Iterable[str]) -> List[str]: ...

    def record(self, passed: Iterable[str]) -> None: ...

    def record_clean(self, status: int, tests: Iterable[str]) -> None: ...


class Unremembered:
    """A run that reads and writes no record (a full run, --stress, CI, the switch off)."""

    def unpassed(self, tests: Iterable[str]) -> List[str]:
        return list(tests)

    def record(self, passed: Iterable[str]) -> None:
        pass

    def record_clean(self, status: int, tests: Iterable[str]) -> None:
        pass


@dataclass
class Ledger:
    """One run's view of the store: `keys()` makes a fresh Keys, `stamp(test)` is what the test runs under."""
    store: Passed
    keys: Callable[[], Keys]
    stamp: Callable[[str], str]
    clock: Callable[[], float]
    started: Dict[str, str]

    def unpassed(self, tests: Iterable[str]) -> List[str]:
        """Of `tests`, those with no recorded pass on the inputs they have now."""
        keys = self.keys()
        self.started = {t: keys.of(t, self.stamp(t)) for t in tests}
        return [t for t, key in self.started.items() if not self.store.has(key)]

    def record(self, passed: Iterable[str]) -> None:
        """A pass of each of `passed` whose inputs are still those it started with."""
        keys = self.keys()
        for test in passed:
            if self.started.get(test) == keys.of(test, self.stamp(test)):
                self.store.add(self.started[test], test)
        self.store.prune(self.clock())

    def record_clean(self, status: int, tests: Iterable[str]) -> None:
        """A run of all of `tests` that ended with `status` (--linux: one status for them all)."""
        if status == 0:
            self.record(tests)


def skipped_line(skipped: int, selected: int) -> str:
    if skipped == selected:
        return f"run-script-tests: all {selected} selected test(s) already passed on these inputs, none run"
    return f"run-script-tests: {skipped} of {selected} selected test(s) already passed on these inputs, not run again"
