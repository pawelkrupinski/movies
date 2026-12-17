#!/usr/bin/env python3
"""Run the race / concurrency harnesses many times over, to surface the interleavings a single CI run almost never meets.
The nightly stress workflow runs this with 50; a push runs each once.

A harness that fails 1 time in 50 is a real race that will redden some push, some day, and be "fixed" by a rerun. Here
it fails the night it can, with a count. Every iteration runs even after a failure, so the count is honest; the run
fails if any iteration did.

Usage: stress-races.sh <iterations> [unit|it|all]
  unit  the in-JVM harnesses (no Mongo)
  it    the Mongo-backed ones (MONGODB_URI / MONGODB_DB must point at a replica set)

The list is HERE, once (StressAndEmulatorScheduleSpec reads it). A listed harness whose class no longer exists fails the
run rather than being silently dropped; a new harness is added by adding its line.

Stdlib only. nightly-stress.yml runs it by the name scripts/ci/stress-races.sh; tested by stress_races_test.py
beside it."""
from __future__ import annotations

import collections
import os
import re
import shutil
import subprocess
import sys
from typing import Dict, List, Mapping, Protocol, Sequence
import ci_machine  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = "target/stress-races"
REPORTS = ("target/test-reports/unit", "target/test-reports/it")

# "<module>/<Config> <fully qualified class>"
UNIT = (
    "worker/Test tools.ConcurrentCandidateProbeSpec",
    "worker/Test services.sharecards.ShareCardConcurrencySpec",
    "common/Test tools.BoundedParallelSpec",
    "worker/Test tools.AdaptiveParallelSpec",
    "scrapers/Test tools.ParallelDetailFetchSpec",
    "worker/Test diagnostics.FilmwebDiffParallelFetchSpec",
)
IT = (
    "web/IntegrationTest integration.HiddenFilmsConcurrentWritesIntegrationSpec",
    "worker/IntegrationTest integration.TaskClaimsAcrossWorkersIntegrationSpec",
)
SCOPES = {"unit": UNIT, "it": IT, "all": UNIT + IT}


class Host(Protocol):
    """What a stress run asks of the checkout and of sbt: `SbtHost` answers from the machine, a unit test's from a table."""

    def declares(self, directory: str, pattern: str) -> bool: ...

    def reset(self) -> None: ...

    def run_sbt(self, command: str) -> bool: ...

    def log_tail(self) -> str: ...

    def failed_tests(self) -> List[str]: ...

    def append_failures(self, rows: str) -> None: ...

    def keep_reports(self, number: int) -> None: ...

    def failures(self) -> List[str]: ...

    def shutdown(self) -> None: ...

    def append_summary(self, path: str, text: str) -> None: ...


def missing(harnesses: Sequence[str], host: Host) -> List[str]:
    """An error for every listed class that is not where its line says."""
    errors: List[str] = []
    for line in harnesses:
        target, cls = line.split()
        module, config = target.split("/", 1)
        directory = f"{module}/src/it" if config == "IntegrationTest" else f"{module}/src/test"
        if not host.declares(directory, "class " + cls.rsplit(".", 1)[-1]):
            errors.append(f"::error::stress-races.sh lists {cls} under {target}, but no such class is in {directory}")
    return errors


def commands(harnesses: Sequence[str]) -> List[str]:
    """One testOnly per module/config: "<target>/testOnly <class> <class>...", the targets sorted."""
    by_target: Dict[str, List[str]] = collections.defaultdict(list)
    for line in harnesses:
        target, cls = line.split()
        by_target[target].append(cls)
    return [f"{target}/testOnly {' '.join(by_target[target])}" for target in sorted(by_target)]


class SbtHost:
    """The checkout and `sbt --client` (the leaf: each call one effect, no decision beyond a status)."""

    def declares(self, directory: str, pattern: str) -> bool:
        return subprocess.run(["git", "grep", "-qw", "-e", pattern, "--", directory]).returncode == 0

    def reset(self) -> None:
        for stale in (OUT, *REPORTS):
            shutil.rmtree(stale, ignore_errors=True)
        os.makedirs(OUT)
        ci_machine.write_text(self.failures_path(), "")

    def run_sbt(self, command: str) -> bool:
        with open(self.log_path(), "w") as sink:
            return subprocess.run(["sbt", "--client", command], stdout=sink, stderr=subprocess.STDOUT).returncode == 0

    def log_path(self) -> str:
        return os.path.join(OUT, "iteration.log")

    def log_tail(self) -> str:
        with open(self.log_path(), errors="replace") as f:
            return "".join(f.readlines()[-60:])

    def failed_tests(self) -> List[str]:
        done = subprocess.run([sys.executable, os.path.join(HERE, "junit_failures.py"), *REPORTS],
                              stdout=subprocess.PIPE, text=True)
        return done.stdout.splitlines()

    def append_failures(self, rows: str) -> None:
        ci_machine.append_text(self.failures_path(), rows)

    def keep_reports(self, number: int) -> None:
        if os.path.isdir("target/test-reports"):
            shutil.copytree("target/test-reports", os.path.join(OUT, f"iteration-{number}"), dirs_exist_ok=True)

    def failures_path(self) -> str:
        return os.path.join(OUT, "failures.tsv")

    def failures(self) -> List[str]:
        return ci_machine.read_text(self.failures_path()).splitlines()

    def shutdown(self) -> None:
        subprocess.run(["sbt", "--client", "shutdown"], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    def append_summary(self, path: str, text: str) -> None:
        ci_machine.append_text(path, text)


def failure_rows(number: int, tests: Sequence[str]) -> str:
    """failures.tsv's lines for iteration `number`: its failed tests, a line each."""
    return "".join(f"{number}\t{test}\n" for test in tests)


def iteration(number: int, total: int, runs: Sequence[str], host: Host) -> bool:
    """Every command once; on a failure its log's tail, the failed tests and the reports kept. True when it passed."""
    passed = True
    for command in runs:
        if not host.run_sbt(command):
            passed = False
            sys.stdout.write(host.log_tail())
    if not passed:
        host.append_failures(failure_rows(number, host.failed_tests()))
        host.keep_reports(number)
    print(f"iteration {number}/{total}: {'ok' if passed else 'FAILED'}", flush=True)
    return passed


def summary(iterations: int, scope: str, failed: int, failures: List[str]) -> str:
    lines = [f"### Race harnesses × {iterations} ({scope})", "", f"{iterations - failed}/{iterations} iterations passed."]
    if failures:
        counts = collections.Counter(line.split("\t", 1)[1] for line in failures)
        lines += ["", "| Failed in | Class | Test |", "|---|---|---|"]
        for test, count in sorted(counts.items(), key=lambda kv: (kv[1], kv[0]), reverse=True):
            cls, _, name = test.partition("\t")
            lines.append(f"| {count}/{iterations} | `{cls}` | {name} |")
    return "\n".join(lines) + "\n"


def stress(iterations: int, scope: str, env: Mapping[str, str], host: Host) -> int:
    harnesses = SCOPES[scope]
    errors = missing(harnesses, host)
    if errors:
        print("\n".join(errors), flush=True)
        return 1
    runs = commands(harnesses)
    host.reset()
    failed = sum(0 if iteration(number, iterations, runs, host) else 1 for number in range(1, iterations + 1))
    host.shutdown()
    text = summary(iterations, scope, failed, host.failures())
    sys.stdout.write(text)
    if env.get("GITHUB_STEP_SUMMARY"):
        host.append_summary(env["GITHUB_STEP_SUMMARY"], text)
    return 0 if failed == 0 else 1


def main(argv: List[str], env: Mapping[str, str]) -> int:
    if not argv or not argv[0]:
        print("stress-races.sh: iterations", file=sys.stderr)
        return 1
    if not re.fullmatch(r"[1-9][0-9]{0,3}", argv[0]):
        print("iterations must be a number, 1-9999", file=sys.stderr)
        return 2
    scope = argv[1] if len(argv) > 1 else "all"
    if scope not in SCOPES:
        print("scope must be unit, it or all", file=sys.stderr)
        return 2
    top = subprocess.run(["git", "rev-parse", "--show-toplevel"], stdout=subprocess.PIPE, text=True)
    if top.returncode != 0:
        return 1
    os.chdir(top.stdout.strip())
    return stress(int(argv[0]), scope, env, SbtHost())


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], ci_machine.environment()))
