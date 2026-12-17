#!/usr/bin/env python3
"""Every instrumented (androidTest) class ALONE, in an order drawn from a seed -- the emulator lane of the nightly
order-independence workflow. The ordinary connectedDebugAndroidTest run always meets the classes in one order, on one
app install whose prefs and caches carry over from class to class, so a class that passes only because another ran
first looks healthy forever. Each class here gets its own connectedDebugAndroidTest run (devtest.sh -- installed fresh
and uninstalled after), in a seeded order. Reproduce a failure with the seed it prints:

    android/scripts/devtest-shuffled.sh <seed> [--skip-live-youtube]

Every class's run writes its report to the same Gradle paths, so a failing class's report would be overwritten by the
next class's: a copy is kept per failing class under app/build/order-independence/<class>/. ORDER_FAILED_FILE: where
the failing classes go, one a line, for Order independence's control pass (scripts/ci/order_compare.py leg)."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from seams.tool_files import Files  # noqa: E402
from processes import machine  # noqa: E402
from mobile.seeded_order import seeded_order, shuffle_report  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

NAME = "devtest-shuffled"
# Where a connected run leaves its report and its results, and the name each is kept under
REPORTS = (("build/reports/androidTests/connected", "reports"),
           ("build/outputs/androidTest-results/connected", "results"))


def class_name(path: str, sources: str) -> str:
    """The class a Kotlin file under `sources` declares (one top-level test class per file)."""
    return os.path.relpath(path, sources)[:-len(".kt")].replace(os.sep, ".")


def test_classes(files: Files, sources: str) -> List[str]:
    """Every Kotlin file with a JUnit @Test under `sources`, as a class name (none when there is no such directory)."""
    if not files.is_dir(sources):
        return []
    return sorted(class_name(path, sources) for path in files.under(sources)
                  if path.endswith(".kt") and "@Test" in files.read_text(path, errors="replace"))


class Shuffled:
    def __init__(self, runner: Runner, files: Files, env: Mapping[str, str], android: str, args: Sequence[str]) -> None:
        self.runner = runner
        self.files = files
        self.env = env
        self.android = android
        self.args = list(args)
        self.kept = os.path.join(android, "app", "build", "order-independence")

    def passes_alone(self, test_class: str) -> bool:
        # closed stdin: adb and Gradle's client both read theirs
        print(f"::group::{test_class}", flush=True)
        argv = [os.path.join(self.android, "scripts", "devtest.sh"), *self.args, test_class]
        passed = self.runner.run(Command(argv, self.env, closed_stdin=True)) == 0
        if not passed:
            self.keep_report(test_class)
        print("::endgroup::", flush=True)
        return passed

    def keep_report(self, test_class: str) -> None:
        for source, name in REPORTS:
            report = os.path.join(self.android, "app", source)
            if self.files.is_dir(report):
                self.files.copy_tree(report, os.path.join(self.kept, test_class, name))
            self.files.make_directories(os.path.join(self.kept, test_class))


def run(argv: Sequence[str], env: Mapping[str, str], runner: Runner, files: Files) -> int:
    if not argv or not argv[0]:
        print(f"usage: {NAME}.sh <seed> [--skip-live-youtube]", file=sys.stderr)
        return 1
    seed, args = argv[0], argv[1:]
    android = os.path.dirname(HERE)
    sources = os.path.join(android, "app", "src", "androidTest", "java")
    ordered = seeded_order(seed, test_classes(files, sources))
    if not ordered:
        print(f"{NAME}: no androidTest classes under {sources}", file=sys.stderr)
        return 1
    print(f"{NAME}: seed {seed} — {len(ordered)} classes, each alone — reproduce with "
          f"android/scripts/{NAME}.sh {seed} {' '.join(args)}", flush=True)
    shuffled = Shuffled(runner, files, env, android, args)
    files.remove_tree(shuffled.kept)
    failed = [test_class for test_class in ordered if not shuffled.passes_alone(test_class)]
    return shuffle_report(NAME, "classes", seed, len(ordered), failed, env, files)


def main() -> int:
    return run(sys.argv[1:], machine.environment(), SubprocessRunner(), Files.here())


if __name__ == "__main__":
    sys.exit(main())
