#!/usr/bin/env python3
"""Every `swift test` case ALONE, in an order drawn from a seed -- the iOS lane of the nightly order-independence
workflow. `swift test` has no shuffle and XCTest always runs a process's tests in name order, so a test that passes
only because another ran first (or never ran first) in that process, or because of what an earlier process left on
disk (UserDefaults suites, the caches directory), looks healthy forever. Running each case in its own process, in a
seeded order, meets both. Reproduce a failure with the seed it prints:

    ios/scripts/swift-test-shuffled.sh <seed>

SWIFTPM_FLAGS: words added to every swift invocation -- Order independence's `--disable-sandbox`: its tests already
run inside scripts/ci/no-network's sandbox-exec, and SwiftPM's own manifest sandbox cannot nest in it
("sandbox-exec: sandbox_apply: Operation not permitted").

ORDER_FAILED_FILE: where the failing cases go, one a line, for Order independence's control pass
(scripts/ci/order_compare.py leg)."""
from __future__ import annotations

import os
import re
import sys
from typing import List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from seams.tool_files import Files  # noqa: E402
from processes import machine  # noqa: E402
from mobile.seeded_order import seeded_order, shuffle_report  # noqa: E402
from tool_process import Captured, Command, Runner, SubprocessRunner  # noqa: E402

NAME = "swift-test-shuffled"
# The characters an extended regex reads as operators (the shell tool's `sed 's/[.[\*^$()+?{}|]/\\&/g'`)
REGEX_OPERATOR = re.compile(r"([.\[\\*^$()+?{}|])")
EXECUTED = re.compile(r"Executed ([0-9]+) tests?")


def exact_pattern(test: str) -> str:
    """The `--filter` regex matching `test` and nothing else."""
    return "^" + REGEX_OPERATOR.sub(r"\\\1", test) + "$"


def executed_count(log: str) -> Optional[str]:
    """XCTest's last "Executed N test(s)" count: the whole run's tally."""
    counts = EXECUTED.findall(log)
    return counts[-1] if counts else None


class Swift:
    """`swift` runs over the package, one command a call (the leaf: the cases and their order are Shuffled's)."""

    def __init__(self, runner: Runner, env: Mapping[str, str], package: str) -> None:
        self.runner = runner
        self.env = env
        self.package = package

    def argv(self, subcommand: Sequence[str], *args: str) -> List[str]:
        """`swift <subcommand> $SWIFTPM_FLAGS --package-path <package> <args>`, the shell tool's word order."""
        return ["swift", *subcommand, *self.env.get("SWIFTPM_FLAGS", "").split(), "--package-path", self.package,
                *args]

    def build_tests(self) -> int:
        return self.runner.run(Command(self.argv(["build"], "--build-tests"), self.env))

    def list_tests(self) -> Captured:
        return self.runner.capture(Command(self.argv(["test", "list"], "--skip-build"), self.env))

    def run_alone(self, test: str, log: str) -> int:
        """`test` run alone, its output into `log` (closed stdin)."""
        argv = self.argv(["test"], "--skip-build", "--filter", exact_pattern(test))
        return self.runner.run(Command(argv, self.env, log=log, closed_stdin=True))


def listed_tests(code: int, stdout: str) -> Optional[List[str]]:
    """The cases `swift test list` printed, None when it failed."""
    return stdout.splitlines() if code == 0 else None


class Shuffled:
    def __init__(self, swift: Swift, files: Files, scratch: str) -> None:
        self.swift = swift
        self.files = files
        self.log = os.path.join(scratch, "case.log")

    def listed(self) -> Optional[List[str]]:
        if self.swift.build_tests() != 0:
            return None
        listing = self.swift.list_tests()
        sys.stderr.write(listing.stderr)
        return listed_tests(listing.code, listing.stdout)

    def passes_alone(self, test: str) -> bool:
        """`test` run alone: a pass is exit 0 with exactly ONE test executed -- `swift test` exits 0 when the filter
        matches nothing ("No matching test cases were run"), so a case the pattern misses would pass unrun."""
        status = self.swift.run_alone(test, self.log)
        output = self.files.read_bytes(self.log).decode(errors="replace")
        passed, said = alone_outcome(status, executed_count(output), test, output)
        print(said, end="", flush=True)
        return passed


def alone_outcome(status: int, executed: Optional[str], test: str, output: str) -> "tuple[bool, str]":
    """Whether `test` passed alone, and what is said of it: nothing for a pass, else why (when the exit was 0 but not
    exactly one test ran) and the output's last 40 lines."""
    if status == 0 and executed == "1":
        return True, ""
    why = f"{NAME}: expected exactly 1 test to run, saw {executed or 'none'}\n" if status == 0 else ""
    return False, f"{why}FAILED alone: {test}\n" + "".join(output.splitlines(keepends=True)[-40:])


def run(argv: Sequence[str], env: Mapping[str, str], runner: Runner, files: Files, scratch: str) -> int:
    if not argv or not argv[0]:
        print(f"usage: {NAME}.sh <seed>", file=sys.stderr)
        return 1
    seed = argv[0]
    shuffled = Shuffled(Swift(runner, env, os.path.dirname(HERE)), files, scratch)
    tests = shuffled.listed()
    if tests is None:
        return 1
    ordered = seeded_order(seed, tests)
    if not ordered:
        print(f"{NAME}: no tests listed", file=sys.stderr)
        return 1
    print(f"{NAME}: seed {seed} — {len(ordered)} cases, each alone — reproduce with ios/scripts/{NAME}.sh {seed}",
          flush=True)
    failed = [test for test in ordered if not shuffled.passes_alone(test)]
    return shuffle_report(NAME, "cases", seed, len(ordered), failed, env, files)


def main() -> int:
    files = Files.here()
    with files.scratch(f"{NAME}-") as scratch:
        return run(sys.argv[1:], machine.environment(), SubprocessRunner(), files, scratch)


if __name__ == "__main__":
    sys.exit(main())
