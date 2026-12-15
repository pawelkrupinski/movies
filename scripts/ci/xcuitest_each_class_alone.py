#!/usr/bin/env python3
"""Every XCUITest class ALONE, each in its own `xcodebuild test-without-building` on the booted $DESTINATION, so none
can lean on state another class left behind (order-independence.yml's ios job, after a build-for-testing into
build/dd). Run from the checkout:

    DESTINATION=<an xcodebuild -destination> scripts/ci/xcuitest-each-class-alone.sh

Every class runs even after a failure; the step then fails naming the classes. A failed class's group opens with
an error per failed test carrying its own assertion at its file and line (xcresult_annotations.py), then the tail of
its xcodebuild log: the first error a failed step prints is the line its red is known by. That is also why this is
a script and not the workflow's `run:` block: GitHub echoes a `run:` block into the log, and its
`echo "::error::..."` lines were read as the failure -- Order independence #28-#31 failed in four different ways
and read as one red. Each test is bounded: a hung one fails at its allowance, naming itself.
Result bundles and logs: build/alone/<class>.xcresult, build/alone/<class>.log (the runner's warm-up:
build/alone/runner-warm-up.*). XCUITEST_WARMUP_TEST (default WARMUP_TEST) is its test; XCUITEST_SETTLE_SECONDS
(default SETTLE_SECONDS) bounds the wait for the host to settle.
XCUITEST_DIR (default ios/KinowoUITests) stands in for the classes' directory in its test.

FIRST LAUNCH BEFORE THE FIRST CLASS: a fresh Simulator's first launch of the app is minutes of system work (Order
independence #77: 148 s, and XCUITest's launch timed out; every later launch ~16 s), and it fell on whichever class
sorts first, every run CardShareMenuUITests (#74 a press read as a tap in the same stall). The workflow boots the
Simulator first; this installs the built app and launches it once, outside any test. A warm-up that fails or hangs
only warns: the classes still say for themselves whether they pass.
It launches as FixtureLaunch.intoGrid does (the UI-test flags, a pinned country, language and city, the fixture
listing): a bare launch asked for the location (Order independence #82: "Allow “Showtimes” to use your location?" was
still up when CardShareMenuUITests began, handled by XCUITest's "Don't Allow", and its second test's launch then
failed to terminate the first's app). No test ever meets that prompt; the warm-up must not leave it either.

AND THE TEST RUNNER'S FIRST RUN BEFORE THE FIRST CLASS (Order independence #115): the app warm, XCUITest's own first
run on a fresh Simulator -- its runner app's install and launch, the automation session, the accessibility stack --
still cost ~70 s, and it fell inside whichever class sorts first: CardShareMenuUITests' long-press test took 81 s
(13.7 s warm) and its hold read as no press, labelled ORDER by the control pass though no class ran before it. One
throwaway run of a quick test pays it; it only warns, its result counts for nothing.

AND THE HOST SETTLED BEFORE THE FIRST CLASS (Order independence #150; #146 before it): `simctl bootstatus` returns long
before a fresh Simulator's services are done starting, and on the small hosted runner (3 cores, 7 GB) load1 was still 290-380 when
the first class ran: every accessibility find took 1.5 s against 0.1 s, and CardShareMenuUITests' 2 s hold reached the
starved app as a tap (the detail opened, no menu) though the same test had passed a minute earlier, in the warm-up.
The warm-ups done, the tool waits for load1 to fall to SETTLED_LOAD; a host still busy at the bound only warns.

Tested by xcuitest_each_class_alone_test.py beside it; the name the workflow runs is the .sh, a thin exec of this."""
from __future__ import annotations

import re
import sys
from itertools import filterfalse
from pathlib import Path
from typing import Callable, List, Mapping, NamedTuple, Optional, Sequence

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "lib"))
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

CLASS_DECLARATION = re.compile(r"class\s+([A-Za-z0-9_]+)\s*:\s*XCTestCase")
PROJECT = ["-project", "ios/Kinowo.xcodeproj", "-scheme", "Kinowo"]
DEFAULT_APP = "build/dd/Build/Products/Debug-iphonesimulator/Kinowo.app"


def classes_in(files: Files, directory: str) -> List[str]:
    found: set[str] = set()
    for swift in files.list(directory, ".swift") if files.is_dir(directory) else []:
        found.update(CLASS_DECLARATION.findall(files.read_text(f"{directory}/{swift}", errors="replace")))
    return sorted(found)


# The runner's first run: a quick launch test.
WARMUP_TEST = "RepertoireLaunchUITests/testAppLaunches"
# Ten runnable threads for each of the hosted runner's three cores; the boot storm is in the hundreds.
SETTLED_LOAD = 30.0
SETTLE_SECONDS = 600
SETTLE_POLL_SECONDS = 10


class Host(NamedTuple):
    """What the tool reads of the machine, and how it waits on it."""
    monotonic: Callable[[], float]
    load1: Callable[[], float]
    sleep: Callable[[float], None]


def settling(load: float, waited: float, bound: float) -> bool:
    """Whether to wait on: the host is still busier than SETTLED_LOAD, and the bound is not reached."""
    return load > SETTLED_LOAD and waited < bound


def settle_line(first: float, last: float, waited: int) -> str:
    """What the wait came to, a warning when the host never settled."""
    if last > SETTLED_LOAD:
        return f"::warning::the host did not settle in {waited}s (load1 {first:.0f} -> {last:.0f}): the first class runs on a busy host"
    return f"the host settled in {waited}s (load1 {first:.0f} -> {last:.0f})"


class EachClassAlone:
    def __init__(self, runner: Runner, env: Mapping[str, str], files: Files, host: Host) -> None:
        self.runner = runner
        self.env = env
        self.files = files
        self.host = host
        self.destination = env["DESTINATION"]
        self.udid = self.destination.split("id=")[-1]

    def xcode(self, only: str, bundle: str, *extra: str) -> List[str]:
        return ["xcodebuild", "test-without-building", *PROJECT, "-destination", self.destination,
                "-derivedDataPath", "build/dd", f"-only-testing:KinowoUITests/{only}", "-resultBundlePath", bundle,
                *extra, "CODE_SIGNING_ALLOWED=NO"]

    def simctl(self, seconds: float, *args: str, env: Optional[Mapping[str, str]] = None) -> bool:
        argv = ["xcrun", "simctl", *args]
        return self.runner.run(Command(argv, {**self.env, **(env or {})}, timeout=seconds)) == 0

    def launch_once(self, bundle: str) -> bool:
        """The built app installed and launched, as FixtureLaunch.intoGrid launches it."""
        launch_env = {"SIMCTL_CHILD_KINOWO_UITEST_FIXTURE": "1", "SIMCTL_CHILD_KINOWO_FORCE_DETECTED_CITY": "warszawa"}
        return (self.simctl(300, "install", self.udid, self.env.get("XCUITEST_APP", DEFAULT_APP))
                and self.simctl(300, "launch", self.udid, bundle, "-UITests", "1", "-selectedCountryCode", "pl",
                                "-selectedLanguageCode", "pl", "-AppleLanguages", "(pl)", "-AppleLocale", "pl",
                                "-selectedCity", "warszawa", env=launch_env))

    def end_launch(self, bundle: str) -> None:
        if not self.simctl(60, "terminate", self.udid, bundle):
            print(f"::warning::could not end the warm-up launch of {bundle}", flush=True)

    def warm_simulator(self) -> None:
        bundle = self.env.get("XCUITEST_BUNDLE_ID", "dev.kinowo.Kinowo")
        started = self.host.monotonic()
        if self.launch_once(bundle):
            print(f"warmed the Simulator: {bundle} installed and launched once in {self.since(started)}s", flush=True)
            self.end_launch(bundle)
        else:
            print(f"::warning::the Simulator warm-up launch of {bundle} failed after {self.since(started)}s: "
                  "the first class pays the first launch", flush=True)

    def warm_runner(self) -> None:
        test = self.env.get("XCUITEST_WARMUP_TEST", WARMUP_TEST)
        started = self.host.monotonic()
        argv = self.xcode(test, "build/alone/runner-warm-up.xcresult")
        if self.runner.run(Command(argv, self.env, log="build/alone/runner-warm-up.log", timeout=600)) == 0:
            print(f"warmed the XCUITest runner: {test} once in {self.since(started)}s", flush=True)
        else:
            print(f"::warning::the XCUITest runner warm-up ({test}) failed after {self.since(started)}s: "
                  "the first class pays the runner's first run", flush=True)

    def settle(self) -> None:
        bound = float(self.env.get("XCUITEST_SETTLE_SECONDS", SETTLE_SECONDS))
        started = self.host.monotonic()
        first = last = self.host.load1()
        while settling(last, self.since(started), bound):
            self.host.sleep(SETTLE_POLL_SECONDS)
            last = self.host.load1()  # a poll round
        print(settle_line(first, last, self.since(started)), flush=True)

    def run_class(self, name: str) -> bool:
        print(f"::group::{name}", flush=True)
        started = self.host.monotonic()
        argv = self.xcode(name, f"build/alone/{name}.xcresult", "-test-timeouts-enabled", "YES",
                          "-default-test-execution-time-allowance", "180", "-maximum-test-execution-time-allowance", "300")
        log = f"build/alone/{name}.log"
        passed = self.runner.run(Command(argv, self.env, log=log)) == 0
        if passed:
            print(f"{name} passed alone in {self.since(started)}s")
        else:
            print(f"{name} FAILED alone after {self.since(started)}s", flush=True)
            self.runner.run(Command([sys.executable, str(HERE / "xcresult_annotations.py"), "--level", "error",
                                     f"build/alone/{name}.xcresult"], self.env))
            print("".join(self.files.read_text(log, errors="replace").splitlines(keepends=True)[-80:]), end="")
        print("::endgroup::", flush=True)
        return passed

    def since(self, started: float) -> int:
        return int(self.host.monotonic() - started)

    def report(self, failed: Sequence[str]) -> int:
        line = "XCUITest classes that fail when run alone:" + "".join(f" {c}" for c in failed)
        if self.env.get("GITHUB_STEP_SUMMARY"):
            self.files.append_text(self.env["GITHUB_STEP_SUMMARY"], line + "\n")
        print(f"::error::{line}", flush=True)
        if self.env.get("ORDER_FAILED_FILE"):  # one a line, for Order independence's control pass (order_compare.py leg)
            self.files.write_text(self.env["ORDER_FAILED_FILE"], "".join(f"{c}\n" for c in failed))
        return 1

    def run_classes(self, classes: Sequence[str]) -> int:
        failed = list(filterfalse(self.run_class, classes))
        return self.report(failed) if failed else 0

    def run(self) -> int:
        directory = self.env.get("XCUITEST_DIR", "ios/KinowoUITests")
        self.warm_simulator()
        self.files.make_directories("build/alone")
        self.warm_runner()
        self.settle()
        classes = classes_in(self.files, directory)
        if classes:
            return self.run_classes(classes)
        print(f"::error::no XCUITest classes found in {directory}")
        return 1


def main() -> int:
    if not ci_machine.environment().get("DESTINATION"):
        print("xcuitest-each-class-alone: DESTINATION: the simulator to run on, as an xcodebuild -destination",
              file=sys.stderr)
        return 1
    return EachClassAlone(SubprocessRunner(), ci_machine.environment(), Files.here(),
                          Host(ci_machine.monotonic, ci_machine.load1, ci_machine.sleep)).run()


if __name__ == "__main__":
    sys.exit(main())
