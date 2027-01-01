#!/usr/bin/env python3
"""Run the race / concurrency harnesses many times over, to surface the interleavings a single CI run almost never meets.
The nightly stress workflow runs this with 50; a push runs each once.

A harness that fails 1 time in 50 is a real race that will redden some push, some day, and be "fixed" by a rerun. Here
it fails the night it can, with a count. Every iteration runs even after a failure, so the count is honest; the run
fails if any iteration did.

Usage: stress-races.sh <iterations> [unit|it|all]
  unit  the in-JVM harnesses (no Mongo)
  it    the Mongo-backed ones (MONGODB_URI / MONGODB_DB must point at a replica set)

AN ITERATION IS ONE `sbt -batch` of its own, NEVER `sbt --client` (Nightly stress #137, 2027-01-01): a client's output
goes through sbt's NetworkTerminal, whose waitForPending (1.13.2, and sbt's develop branch) tests `pending` outside the
monitor it then waits on, so a properties reply landing between the two leaves the server waiting for good with its
terminal's write lock held: every harness had finished, and nothing could say so. A batch sbt writes to its own console.
It costs an sbt boot an iteration, and a failing command ends its iteration (the commands after it do not run in it).

A HUNG ITERATION NAMES ITSELF (Nightly stress #115, 2026-12-21: one half sat 3 h in an iteration that takes a minute,
the job's cap cancelled it, and no log said which harness or where): each has STRESS_ITERATION_LIMIT_SECONDS (default
900). Past it, its log's tail and a thread dump of every JVM (`jcmd <pid> Thread.print`), taken while they still run, go
to stdout and to target/stress-races/hung-<iteration>.txt, a `HUNG` row to failures.tsv, the JVMs are ended and the next
iteration runs.

The list is HERE, once (StressAndEmulatorScheduleSpec reads it). A listed harness whose class no longer exists fails the
run rather than being silently dropped; a new harness is added by adding its line.

Stdlib only. nightly-stress.yml runs it by the name scripts/ci/stress-races.sh; tested by stress_races_test.py
beside it."""
from __future__ import annotations

import collections
import enum
import os
import re
import sys
from typing import Callable, Dict, List, Mapping, Protocol, Sequence
import ci_machine  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = "target/stress-races"
REPORTS = ("target/test-reports/unit", "target/test-reports/it")

# "<module>/<Config> <fully qualified class>"
UNIT = (
    "common/Test tools.BoundedParallelFirstMatchSpec",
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
ITERATION_LIMIT_SECONDS = 900  # an iteration takes an sbt boot and about a minute, the first one's compile a few more
HUNG_ROW = "HUNG\tthe iteration's sbt: hung-<iteration>.txt"  # failures.tsv's <class>\t<test> of a hang


class Outcome(enum.Enum):
    PASSED = "passed"
    FAILED = "failed"
    HUNG = "hung"  # still running at the iteration's limit: killed


class Host(Protocol):
    """What a stress run asks of the checkout and of sbt: `SbtHost` answers from the machine, a unit test's from a table."""

    def declares(self, directory: str, pattern: str) -> bool: ...

    def reset(self) -> None: ...

    def run_sbt(self, commands: Sequence[str], limit_seconds: int, before_kill: Callable[[], None]) -> Outcome: ...

    def dump_jvms(self) -> str: ...

    def stop_jvms(self) -> None: ...

    def keep_hang(self, number: int, report: str) -> None: ...

    def log_tail(self) -> str: ...

    def failed_tests(self) -> List[str]: ...

    def append_failures(self, rows: str) -> None: ...

    def keep_reports(self, number: int) -> None: ...

    def failures(self) -> List[str]: ...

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
    """The checkout and `sbt -batch` (the leaf: each call one effect, no decision beyond a status)."""

    def declares(self, directory: str, pattern: str) -> bool:
        return ci_machine.run(["git", "grep", "-qw", "-e", pattern, "--", directory]).returncode == 0

    def reset(self) -> None:
        for stale in (OUT, *REPORTS):
            ci_machine.remove_tree(stale)
        ci_machine.make_directories(OUT)
        ci_machine.write_text(self.failures_path(), "")

    def run_sbt(self, commands: Sequence[str], limit_seconds: int, before_kill: Callable[[], None]) -> Outcome:
        def stop(_waited: float) -> bool:
            before_kill()
            return False

        with ci_machine.open_text(self.log_path(), "w") as sink:
            status = ci_machine.run_while(["sbt", "-batch", *commands], ci_machine.environment(), limit_seconds, stop,
                                          stdout=sink, stderr=ci_machine.STDOUT)
        return outcome_of(status)

    def jvm_pids(self) -> List[str]:
        """The JVMs `jcmd -l` lists (sbt, its forked test JVMs), jcmd's own aside."""
        listed = ci_machine.run(["jcmd", "-l"], stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT)
        return jvm_pids(listed.stdout)

    def dump_jvms(self) -> str:
        pids = self.jvm_pids()
        return dumps_text(pids, [self.thread_dump(pid) for pid in pids])

    def thread_dump(self, pid: str) -> str:
        return ci_machine.run(["jcmd", pid, "Thread.print"], stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT).stdout

    def stop_jvms(self) -> None:
        for pid in self.jvm_pids():
            ci_machine.run(["kill", "-9", pid], stdout=ci_machine.DEVNULL, stderr=ci_machine.DEVNULL)

    def keep_hang(self, number: int, report: str) -> None:
        ci_machine.write_text(os.path.join(OUT, f"hung-{number}.txt"), report)

    def log_path(self) -> str:
        return os.path.join(OUT, "iteration.log")

    def log_tail(self) -> str:
        return "".join(list(ci_machine.lines(self.log_path(), errors="replace"))[-60:])

    def failed_tests(self) -> List[str]:
        done = ci_machine.run([sys.executable, os.path.join(HERE, "junit_failures.py"), *REPORTS],
                              stdout=ci_machine.PIPE)
        return done.stdout.splitlines()

    def append_failures(self, rows: str) -> None:
        ci_machine.append_text(self.failures_path(), rows)

    def keep_reports(self, number: int) -> None:
        if ci_machine.is_directory("target/test-reports"):
            ci_machine.copy_tree("target/test-reports", os.path.join(OUT, f"iteration-{number}"))

    def failures_path(self) -> str:
        return os.path.join(OUT, "failures.tsv")

    def failures(self) -> List[str]:
        return ci_machine.read_text(self.failures_path()).splitlines()

    def append_summary(self, path: str, text: str) -> None:
        ci_machine.append_text(path, text)


def jvm_pids(listing: str) -> List[str]:
    """The pids of `jcmd -l`'s lines ("<pid> <main class> ..."), jcmd's own (sun.tools.jcmd.JCmd) aside."""
    firsts = [(line.split() or [""])[0] for line in listing.splitlines() if "sun.tools.jcmd" not in line]
    return [first for first in firsts if first.isdigit()]


def outcome_of(status: "int | None") -> Outcome:
    """An iteration's exit status as its outcome; None: still running at its limit."""
    if status is None:
        return Outcome.HUNG
    return Outcome.PASSED if status == 0 else Outcome.FAILED


def dumps_text(pids: Sequence[str], dumps: Sequence[str]) -> str:
    """Each JVM's thread dump under its pid's header, or a line saying jcmd listed none."""
    text = "".join(f"--- jcmd {pid} Thread.print\n{dump}" for pid, dump in zip(pids, dumps))
    return text or "--- no JVM listed by jcmd -l\n"


def hang_report(number: int, limit_seconds: int, tail: str, dumps: str) -> str:
    """What a hung iteration leaves: which, after how long, its log's tail (how far it got) and every JVM's threads."""
    return (f"::error::stress-races: iteration {number} still running after {limit_seconds} s: killed\n"
            f"--- its log's tail\n{tail}{dumps}")


def failure_rows(number: int, tests: Sequence[str]) -> str:
    """failures.tsv's lines for iteration `number`: its failed tests, a line each."""
    return "".join(f"{number}\t{test}\n" for test in tests)


def report_hang(number: int, limit_seconds: int, host: Host) -> None:
    """A hung iteration's report printed and kept, read while its JVMs still run."""
    report = hang_report(number, limit_seconds, host.log_tail(), host.dump_jvms())
    sys.stdout.write(report)
    host.keep_hang(number, report)


def iteration(number: int, total: int, runs: Sequence[str], limit_seconds: int, host: Host) -> bool:
    """Every command once, up to one that fails; on a failure the log's tail, the failed tests and the reports kept, and
    on a hang its report, a `HUNG` row and the JVMs ended. True when it passed."""
    outcome = host.run_sbt(runs, limit_seconds, lambda: report_hang(number, limit_seconds, host))
    if outcome is Outcome.FAILED:
        sys.stdout.write(host.log_tail())
    elif outcome is Outcome.HUNG:
        host.stop_jvms()
    passed = outcome is Outcome.PASSED
    if not passed:
        hung = [HUNG_ROW] if outcome is Outcome.HUNG else []
        host.append_failures(failure_rows(number, [*host.failed_tests(), *hung]))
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


def stress(iterations: int, scope: str, env: Mapping[str, str], host: Host,
           limit_seconds: int = ITERATION_LIMIT_SECONDS) -> int:
    harnesses = SCOPES[scope]
    errors = missing(harnesses, host)
    if errors:
        print("\n".join(errors), flush=True)
        return 1
    runs = commands(harnesses)
    host.reset()
    failed = sum(0 if iteration(number, iterations, runs, limit_seconds, host) else 1
                 for number in range(1, iterations + 1))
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
    limit = env.get("STRESS_ITERATION_LIMIT_SECONDS", str(ITERATION_LIMIT_SECONDS))
    if not re.fullmatch(r"[1-9][0-9]{0,5}", limit):
        print("STRESS_ITERATION_LIMIT_SECONDS must be a number of seconds", file=sys.stderr)
        return 2
    top = ci_machine.run(["git", "rev-parse", "--show-toplevel"], stdout=ci_machine.PIPE)
    if top.returncode != 0:
        return 1
    ci_machine.change_directory(top.stdout.strip())
    return stress(int(argv[0]), scope, env, SbtHost(), int(limit))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], ci_machine.environment()))
