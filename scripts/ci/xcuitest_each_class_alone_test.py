#!/usr/bin/env python3
"""scripts/ci/xcuitest-each-class-alone.sh, black-box, with a stub xcodebuild and a stub xcrun (the failed bundle's test
tree), so it runs anywhere. The promise: every XCUITest class runs in its own xcodebuild, even after one fails; the step
then fails naming the classes; and a failed test's first error is its own assertion, at its file and line -- the line
its red is known by (Order independence #28-#31 failed in different classes and read as one red).
Ported from xcuitest-each-class-alone-test.sh; the same cases hold the shell tool and its Python rewrite."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import List, Mapping, Optional, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import xcuitest_each_class_alone as alone  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/xcuitest_each_class_alone.py", "scripts/ci/xcuitest-each-class-alone.sh")
APP = "build/dd/Build/Products/Debug-iphonesimulator/Kinowo.app"

# xcodebuild: records each run's class and arguments, prints a line to the class's log, fails $FAILING.
XCODEBUILD = r"""
for arg in "$@"; do case "$arg" in -only-testing:*) class=${arg##*/} ;; esac; done
case "$*" in *runner-warm-up.xcresult*)
  for arg in "$@"; do case "$arg" in -only-testing:*) echo "xcodebuild warm-up ${arg#-only-testing:KinowoUITests/}" >>"$CALLS.order" ;; esac; done
  [ -z "${RUNNER_WARMUP_FAILS:-}" ]; exit ;;
esac
echo "$class" >>"$CALLS"
echo "xcodebuild $class" >>"$CALLS.order"
echo "$*" >>"$CALLS.args"
echo "error: -[KinowoUITests.$class testLaunches] : xcodebuild's own report for $class"
[ "$class" != "${FAILING:-}" ]
"""
# xcrun simctl <...>: the warm-up, recorded in order with the classes; fails when $WARMUP_FAILS.
# xcrun xcresulttool get test-results tests --path <bundle>: the failed class's tree.
XCRUN = r"""
if [ "$1" = simctl ]; then
  echo "$*" >>"$CALLS.order"
  [ "$2" = launch ] && echo "fixture=${SIMCTL_CHILD_KINOWO_UITEST_FIXTURE:-} city=${SIMCTL_CHILD_KINOWO_FORCE_DETECTED_CITY:-}" >>"$CALLS.order"
  [ -z "${WARMUP_FAILS:-}" ]; exit
fi
cat "$TREE"
"""


class EachClassAloneTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.write("tests/AlphaUITests.swift", "final class AlphaUITests: XCTestCase {}\n")
        self.write("tests/Shared.swift", "@MainActor\nfinal class GammaUITests : XCTestCase {}\n"
                   "final class BetaUITests: XCTestCase {}\nenum FixtureLaunch {}\n")
        os.makedirs(self.path("none"))
        self.fakes.script("xcodebuild", XCODEBUILD)
        self.fakes.script("xcrun", XCRUN)
        self.write("beta.json", """{"testNodes": [{"name": "Kinowo", "nodeType": "Test Plan", "result": "Failed", "children": [
 {"name": "KinowoUITests", "nodeType": "UI test bundle", "result": "Failed", "children": [
  {"name": "BetaUITests", "nodeType": "Test Suite", "result": "Failed", "children": [
   {"name": "testLaunches()", "nodeType": "Test Case", "result": "Failed", "children": [
    {"name": "XCTAssertTrue failed - Expected at least one film card after launch", "nodeType": "Failure Message",
     "sourceLocation": {"filePath": "%s/ios/KinowoUITests/BetaUITests.swift", "lineNumber": 25}}]}]}]}]}]}
""" % self.work)

    def alone(self, failing: str = "", directory: str = "tests", extra: Optional[Mapping[str, str]] = None):
        for name in ("calls", "calls.args", "calls.order", "summary"):
            self.write(name, "")
        env = {"CALLS": self.path("calls"), "FAILING": failing, "TREE": self.path("beta.json"),
               "DESTINATION": "platform=iOS Simulator,id=SIM", "XCUITEST_DIR": self.path(directory),
               "GITHUB_STEP_SUMMARY": self.path("summary"), "ORDER_FAILED_FILE": self.path("failed"),
               "XCUITEST_SETTLE_SECONDS": "0"}  # this machine's own load is not the test's
        env.update(extra or {})
        return self.run_tool(env=env)

    def lines(self, name: str) -> List[str]:
        return self.read(name).splitlines()

    def test_every_class_runs_alone_after_one_failed_and_the_step_fails_naming_it(self) -> None:
        done = self.alone("BetaUITests")
        self.assertEqual(["AlphaUITests", "BetaUITests", "GammaUITests"], self.lines("calls"))
        self.assertEqual(1, sum("-destination platform=iOS Simulator,id=SIM " in a and
                                "-only-testing:KinowoUITests/BetaUITests -resultBundlePath build/alone/BetaUITests.xcresult "
                                "-test-timeouts-enabled YES" in a for a in self.lines("calls.args")))
        self.assertEqual(1, done.code, done.output)
        out = done.stdout.splitlines()
        first = next(l for l in out if "::error" in l or "error:" in l)
        self.assertEqual("::error file=ios/KinowoUITests/BetaUITests.swift,line=25,title=BetaUITests.testLaunches::"
                         "BetaUITests.testLaunches: XCTAssertTrue failed - Expected at least one film card after launch", first)
        self.assertEqual(1, done.stdout.count("xcodebuild's own report for BetaUITests"))
        self.assertEqual(0, done.stdout.count("report for AlphaUITests"))
        self.assertEqual("::error::XCUITest classes that fail when run alone: BetaUITests", out[-1])
        self.assertEqual("XCUITest classes that fail when run alone: BetaUITests", self.read("summary").strip())
        self.assertEqual("BetaUITests", self.read("failed").strip())

    def test_all_passing_warms_the_simulator_then_the_runner_before_the_first_class(self) -> None:
        done = self.alone()
        self.assertEqual(0, done.code, done.output)
        order = self.lines("calls.order")
        self.assertEqual(f"simctl install SIM {APP}|"
                         "simctl launch SIM dev.kinowo.Kinowo -UITests 1 -selectedCountryCode pl -selectedLanguageCode pl "
                         "-AppleLanguages (pl) -AppleLocale pl -selectedCity warszawa|fixture=1 city=warszawa|"
                         "simctl terminate SIM dev.kinowo.Kinowo", "|".join(order[:4]))
        self.assertEqual("xcodebuild warm-up RepertoireLaunchUITests/testAppLaunches|xcodebuild AlphaUITests", "|".join(order[4:6]))
        self.assertEqual(0, done.stdout.count("::error"))

    def test_a_failed_runner_warm_up_only_warns(self) -> None:
        done = self.alone(extra={"RUNNER_WARMUP_FAILS": "1"})
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(3, sum(l.startswith("xcodebuild ") and l[11:12].isupper() for l in self.lines("calls.order")))
        self.assertEqual(1, done.stdout.count("::warning::the XCUITest runner warm-up"))

    def test_a_failed_simulator_warm_up_only_warns(self) -> None:
        done = self.alone(extra={"WARMUP_FAILS": "1"})
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(3, sum(l.startswith("xcodebuild ") and l[11:12].isupper() for l in self.lines("calls.order")))
        self.assertEqual(1, done.stdout.count("::warning::the Simulator warm-up launch"))

    def test_no_class_found_fails_naming_where_it_looked(self) -> None:
        done = self.alone(directory="none")
        self.assertEqual(1, done.code)
        self.assertEqual(f"::error::no XCUITest classes found in {self.path('none')}", done.stdout.splitlines()[-1])


class ClassesInTest(unittest.TestCase):
    def test_classes_are_those_of_the_swift_files_declaring_an_xctestcase_sorted_and_none_where_there_is_no_directory(self) -> None:
        files = Files.in_memory()
        files.write_text("ui/B.swift", "final class BUITests: XCTestCase {}\nclass Helper {}\n")
        files.write_text("ui/A.swift", "class AUITests : XCTestCase {}\n")
        files.write_text("ui/notes.txt", "class NotesUITests: XCTestCase {}\n")
        self.assertEqual(["AUITests", "BUITests"], alone.classes_in(files, "ui"))
        self.assertEqual([], alone.classes_in(files, "absent"))


class RecordingRunner:
    """Every command succeeds; `events` keeps the xcodebuild runs' result bundles in order."""

    def __init__(self, events: List[str]) -> None:
        self.events = events

    def run(self, command: Command) -> int:
        if command.argv[0] == "xcodebuild":
            self.events.append(os.path.basename(command.argv[command.argv.index("-resultBundlePath") + 1]))
        return 0

    def capture(self, command: Command) -> Captured:
        return Captured(0, "", "")


class SettleTest(unittest.TestCase):
    def ran(self, loads: List[float]) -> Tuple[List[str], str]:
        """The run's events -- its xcodebuild runs, and each wait -- and its output, the load read from `loads`."""
        events: List[str] = []
        clock = [0.0]

        def sleep(seconds: float) -> None:
            clock[0] += seconds
            events.append("wait")

        files = Files.in_memory()
        files.write_text("ui/A.swift", "class AUITests: XCTestCase {}\n")
        host = alone.Host(lambda: clock[0], lambda: loads.pop(0) if len(loads) > 1 else loads[0], sleep)
        env = {"DESTINATION": "platform=iOS Simulator,id=X", "XCUITEST_DIR": "ui"}
        with contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual(0, alone.EachClassAlone(RecordingRunner(events), env, files, host).run())
        return events, out.getvalue()

    def test_the_first_class_waits_for_the_boot_storm_to_end_after_the_warm_ups(self) -> None:
        events, out = self.ran([456.6, 294.4, 29.0])
        self.assertEqual(["runner-warm-up.xcresult", "wait", "wait", "AUITests.xcresult"], events)
        self.assertIn("the host settled in 20s (load1 457 -> 29)", out)

    def test_a_settled_host_is_not_waited_on(self) -> None:
        self.assertEqual(["runner-warm-up.xcresult", "AUITests.xcresult"], self.ran([12.0])[0])

    def test_a_host_that_never_settles_only_warns_at_the_bound(self) -> None:
        events, out = self.ran([300.0])
        self.assertEqual(["wait"] * 60, events[1:-1])
        self.assertIn("::warning::the host did not settle in 600s (load1 300 -> 300)", out)


if __name__ == "__main__":
    unittest.main()
