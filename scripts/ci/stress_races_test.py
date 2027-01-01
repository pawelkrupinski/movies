#!/usr/bin/env python3
"""scripts/ci/stress-races.sh, black-box, in a scratch checkout holding the harness classes it names (found by asking
the tool which ones are missing, so the list stays the tool's own), against a stub `sbt` that fails the calls it
is told to and writes their JUnit reports. The promise: every iteration runs even after a failure, each one batch sbt
(never a client: Nightly stress #137) with one testOnly per module and config; each failed test is counted by iteration into failures.tsv and the summary; a listed class that is
gone fails the run before any sbt. It had no test."""
from __future__ import annotations

import os
import re
import sys
import unittest
from typing import Callable, List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import stress_races  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/stress_races.py", "scripts/ci/stress-races.sh")
MISSING = re.compile(r"^::error::stress-races\.sh lists ([\w.]+) under (\S+), but no such class is in (\S+)$")

# sbt -batch <command>...: each call (an iteration) counted; the calls STUB_FAIL names (1-based, comma-separated) fail,
# each leaving a JUnit report whose failed test is its last command's first class's `races` (the same report again on
# every failure).
SBT = r"""
import os
counter = env["STUB_COUNTER"]
calls = (int(open(counter).read()) if os.path.exists(counter) else 0) + 1
open(counter, "w").write(str(calls))
print("sbt ran " + argv[-1])
open(env["STUB_PID"], "w").write(str(os.getpid()))
if str(calls) in env.get("STUB_HANG", "").split(","):
    print("the hung call's own log", flush=True)
    import signal
    signal.pause()  # hangs until the tool's limit kills it
if str(calls) in env.get("STUB_FAIL", "").split(","):
    first = argv[-1].split()[1]
    reports = "target/test-reports/it" if "IntegrationTest" in argv[-1] else "target/test-reports/unit"
    os.makedirs(reports, exist_ok=True)
    with open(os.path.join(reports, "TEST-%s.xml" % first), "w") as f:
        f.write('<testsuite><testcase classname="%s" name="races"><failure/></testcase></testsuite>' % first)
    print("the failing call's own log")
    exit(1)
"""


# jcmd -l lists sbt WHILE IT RUNS (its launcher execs java: once killed there is nothing to dump), a forked test JVM and
# itself; Thread.print answers with a thread parked in the harness
JCMD = r"""
import os
if argv == ["-l"]:
    try:
        os.kill(int(open(env["STUB_PID"]).read()), 0)
        print("4242 xsbt.boot.Boot")
    except ProcessLookupError:
        pass
    print("4343 sbt.ForkMain")
    print("5151 sun.tools.jcmd.JCmd -l")
else:
    print('"pool-1-thread-3" waiting on HarnessUnderTest.races in pid ' + argv[0])
"""


class StressRacesTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("sbt", SBT)
        self.checkout = self.repo("checkout", "-b", "main")
        self.write("checkout/README", "a checkout\n")
        self.git(self.checkout, "add", "-A")
        self.listed: List[str] = []
        for line in self.stress("1", "all").stdout.splitlines():
            found = MISSING.match(line)
            if found:
                cls, target, directory = found.groups()
                self.listed.append(f"{target} {cls}")
                simple = cls.rsplit(".", 1)[-1]
                self.write(f"checkout/{directory}/{simple}.scala", f"final class {simple} extends AnyFlatSpec\n")
        self.git(self.checkout, "add", "-A")
        self.fakes.clear()
        self.out = ""

    def stress(self, *args: str, **env: str) -> cli_harness.Done:
        return self.run_tool(*args, cwd=self.checkout, env={"STUB_COUNTER": self.path("counter"), "STUB_PID": self.path("sbt-pid"),
                                                           "GITHUB_STEP_SUMMARY": self.path("summary"), **env})

    def runs(self, *args: str, **env: str) -> int:
        if os.path.exists(self.path("counter")):
            os.remove(self.path("counter"))
        self.fakes.clear()
        done = self.stress(*args, **env)
        self.out = done.output
        return done.code

    def sbt_commands(self) -> List[str]:
        """Every command handed to sbt, in order; each call a batch of its own."""
        calls = self.fakes.calls("sbt")
        self.assertEqual(["-batch"] * len(calls), [call[0] for call in calls])
        return [command for call in calls for command in call[1:]]

    def failures(self) -> List[str]:
        return self.read("checkout/target/stress-races/failures.tsv").splitlines()

    def test_the_tool_names_both_unit_and_integration_harnesses(self) -> None:
        targets = {line.split()[0] for line in self.listed}
        self.assertIn("worker/Test", targets)
        self.assertIn("worker/IntegrationTest", targets)

    def test_each_iteration_is_one_batch_sbt_with_one_testonly_per_module_and_config(self) -> None:
        self.assertEqual(0, self.runs("2", "all"), self.out)
        targets = sorted({line.split()[0] for line in self.listed})
        expected = [f"{t}/testOnly " + " ".join(line.split()[1] for line in self.listed if line.split()[0] == t)
                    for t in targets]
        # Nightly stress #137: a client's server hung in sbt's own terminal code, every harness finished
        self.assertEqual([["-batch", *expected]] * 2, self.fakes.calls("sbt"))

    def test_unit_runs_only_the_in_jvm_harnesses_and_it_only_the_mongo_ones(self) -> None:
        self.runs("1", "unit")
        self.assertTrue(all("/Test/" in c for c in self.sbt_commands()), self.sbt_commands())
        self.runs("1", "it")
        self.assertTrue(all("/IntegrationTest/" in c for c in self.sbt_commands()), self.sbt_commands())
        self.assertEqual(2, len(self.sbt_commands()))

    def test_all_passing_passes_counting_every_iteration_in_the_summary(self) -> None:
        self.assertEqual(0, self.runs("3", "unit"), self.out)
        self.assertEqual(["iteration 1/3: ok", "iteration 2/3: ok", "iteration 3/3: ok"],
                         [line for line in self.out.splitlines() if line.startswith("iteration ")])
        self.assertEqual("### Race harnesses × 3 (unit)\n\n3/3 iterations passed.\n", self.read("summary"))
        self.assertEqual([], self.failures())

    def test_a_failed_iteration_fails_the_run_yet_every_iteration_runs(self) -> None:
        self.assertEqual(1, self.runs("3", "unit", STUB_FAIL="1"), self.out)
        self.assertEqual(3, len(self.fakes.calls("sbt")))
        self.assertEqual(["iteration 1/3: FAILED", "iteration 2/3: ok", "iteration 3/3: ok"],
                         [line for line in self.out.splitlines() if line.startswith("iteration ")])
        self.assertIn("the failing call's own log", self.out)

    def test_each_failed_test_is_recorded_by_iteration_and_counted_in_the_summary(self) -> None:
        self.assertEqual(1, self.runs("3", "unit", STUB_FAIL="1,3"), self.out)
        first = self.sbt_commands()[-1].split()[1]
        self.assertEqual([f"1\t{first}\traces", f"3\t{first}\traces"], self.failures())
        summary = self.read("summary")
        self.assertIn("1/3 iterations passed.", summary)
        self.assertIn(f"| 2/3 | `{first}` | races |", summary)
        self.assertTrue(os.path.isfile(self.path("checkout/target/stress-races/iteration-1/unit", f"TEST-{first}.xml")))
        self.assertFalse(os.path.exists(self.path("checkout/target/stress-races/iteration-2")))

    def test_a_hung_iteration_leaves_every_jvms_threads_taken_before_its_kill_and_the_run_goes_on(self) -> None:
        # Nightly stress #115: a hung harness sat until the job's cap cancelled it, leaving no word of which or where
        self.fakes.program("jcmd", JCMD)
        self.fakes.program("kill", "")
        code = self.runs("2", "unit", STUB_HANG="1", STRESS_ITERATION_LIMIT_SECONDS="2")
        hung = self.read("checkout/target/stress-races/hung-1.txt")
        self.assertEqual(1, code, self.out)
        self.assertIn("iteration 1 still running after 2 s: killed", hung)
        self.assertIn("the hung call's own log", hung)
        self.assertIn("waiting on HarnessUnderTest.races in pid 4242", hung)
        self.assertIn(hung, self.out)
        self.assertEqual([["-9", "4343"]], self.fakes.calls("kill"))  # the fork, which outlives the killed sbt
        self.assertEqual([f"1\t{stress_races.HUNG_ROW}"], self.failures())
        self.assertEqual(2, len(self.fakes.calls("sbt")))
        self.assertEqual(["iteration 1/2: FAILED", "iteration 2/2: ok"],
                         [line for line in self.out.splitlines() if line.startswith("iteration ")])

    def test_the_iteration_limit_must_be_a_number_of_seconds(self) -> None:
        self.assertEqual(2, self.runs("1", "unit", STRESS_ITERATION_LIMIT_SECONDS="soon"))
        self.assertEqual([], self.sbt_commands())

    def test_the_summary_goes_to_stdout_too(self) -> None:
        self.runs("1", "unit")
        self.assertIn("1/1 iterations passed.", self.out)

    def test_a_listed_class_that_is_gone_fails_before_any_sbt(self) -> None:
        gone = self.listed[0].split()[1].rsplit(".", 1)[-1]
        target = self.listed[0].split()[0]
        module, config = target.split("/")
        directory = f"{module}/src/{'it' if config == 'IntegrationTest' else 'test'}"
        self.git(self.checkout, "rm", "-qf", f"{directory}/{gone}.scala")
        self.assertEqual(1, self.runs("1", "all"))
        self.assertIn(f"::error::stress-races.sh lists {self.listed[0].split()[1]} under {target}, but no such class",
                      self.out)
        self.assertEqual([], self.sbt_commands())

    def test_iterations_must_be_a_number_from_1_to_9999_and_the_scope_known(self) -> None:
        for bad in ("0", "10000", "x", "-1"):
            self.assertEqual(2, self.runs(bad, "unit"), bad)
        self.assertEqual(2, self.runs("1", "everything"))
        self.assertNotEqual(0, self.runs())
        self.assertEqual([], self.sbt_commands())

    def test_a_previous_runs_reports_are_cleared_first(self) -> None:
        self.write("checkout/target/test-reports/unit/TEST-old.xml",
                   '<testsuite><testcase classname="Old" name="stale"><failure/></testcase></testsuite>')
        self.write("checkout/target/stress-races/iteration-9/x", "old")
        self.assertEqual(1, self.runs("1", "unit", STUB_FAIL="1"), self.out)
        self.assertNotIn("Old", self.read("checkout/target/stress-races/failures.tsv"))
        self.assertFalse(os.path.exists(self.path("checkout/target/stress-races/iteration-9")))


class InMemoryHost:
    """stress_races.Host over tables: which classes are declared, which sbt calls fail, what the reports say failed."""

    def __init__(self, declared: bool = True, failing: "tuple[int, ...]" = (), failed_tests: "tuple[str, ...]" = (),
                 hanging: "tuple[int, ...]" = ()) -> None:
        self.declared = declared
        self.failing = failing
        self.hanging = hanging
        self.hangs_kept: List[int] = []
        self.stopped = 0
        self.failing_tests = failed_tests
        self.kept: List[int] = []
        self.calls: List[List[str]] = []
        self.recorded: List[str] = []
        self.appended: List[str] = []
        self.was_reset = False

    def declares(self, directory: str, pattern: str) -> bool:
        return self.declared

    def reset(self) -> None:
        self.was_reset = True

    def run_sbt(self, commands: Sequence[str], limit_seconds: int,
                before_kill: Callable[[], None]) -> "stress_races.Outcome":
        self.calls.append(list(commands))
        if len(self.calls) in self.hanging:
            before_kill()
            return stress_races.Outcome.HUNG
        return stress_races.Outcome.FAILED if len(self.calls) in self.failing else stress_races.Outcome.PASSED

    def dump_jvms(self) -> str:
        return "--- the threads\n"

    def stop_jvms(self) -> None:
        self.stopped += 1

    def keep_hang(self, number: int, report: str) -> None:
        self.hangs_kept.append(number)

    def log_tail(self) -> str:
        return "the tail\n"

    def failed_tests(self) -> List[str]:
        return list(self.failing_tests)

    def append_failures(self, rows: str) -> None:
        self.recorded += rows.splitlines()

    def keep_reports(self, number: int) -> None:
        self.kept.append(number)

    def failures(self) -> List[str]:
        return self.recorded

    def append_summary(self, path: str, text: str) -> None:
        self.appended.append(path)


class StressDecisions(unittest.TestCase):
    def stress(self, host: InMemoryHost, iterations: int = 2, scope: str = "unit", env: "dict[str, str] | None" = None) -> int:
        return stress_races.stress(iterations, scope, env or {}, host)

    def test_a_hang_fails_its_iteration_with_a_hung_row_and_the_next_still_runs(self) -> None:
        host = InMemoryHost(hanging=(1,))
        self.assertEqual(1, self.stress(host, iterations=2))
        self.assertEqual([stress_races.commands(stress_races.UNIT)] * 2, host.calls)
        self.assertEqual([f"1\t{stress_races.HUNG_ROW}"], host.recorded)
        self.assertEqual(([1], 1), (host.hangs_kept, host.stopped))

    def test_a_hang_with_no_jvm_listed_says_so_and_a_status_reads_as_its_outcome(self) -> None:
        self.assertEqual("--- no JVM listed by jcmd -l\n", stress_races.dumps_text([], []))
        self.assertEqual("--- jcmd 7 Thread.print\nthreads\n", stress_races.dumps_text(["7"], ["threads\n"]))
        self.assertEqual([stress_races.Outcome.HUNG, stress_races.Outcome.PASSED, stress_races.Outcome.FAILED],
                         [stress_races.outcome_of(status) for status in (None, 0, 1)])

    def test_jvm_pids_are_jcmds_listing_without_jcmd_itself(self) -> None:
        listing = "4242 xsbt.boot.Boot\n5151 sun.tools.jcmd.JCmd -l\n\n77 ForkMain 4567\n"
        self.assertEqual(["4242", "77"], stress_races.jvm_pids(listing))

    def test_a_listed_class_that_is_gone_fails_before_anything_runs(self) -> None:
        host = InMemoryHost(declared=False)
        self.assertEqual(1, self.stress(host))
        self.assertEqual([], host.calls)
        self.assertFalse(host.was_reset)

    def test_every_iteration_runs_after_a_failure_and_the_run_fails(self) -> None:
        host = InMemoryHost(failing=(1,), failed_tests=("C\tt",))
        self.assertEqual(1, self.stress(host, iterations=2))
        self.assertEqual(["1\tC\tt"], host.recorded)
        self.assertEqual([1], host.kept)
        self.assertEqual(2, len(host.calls))

    def test_a_clean_run_passes_and_appends_the_summary_only_when_asked(self) -> None:
        quiet = InMemoryHost()
        self.assertEqual(0, self.stress(quiet))
        self.assertEqual([], quiet.appended)
        asked = InMemoryHost()
        self.assertEqual(0, self.stress(asked, env={"GITHUB_STEP_SUMMARY": "s.md"}))
        self.assertEqual(["s.md"], asked.appended)


if __name__ == "__main__":
    unittest.main()
