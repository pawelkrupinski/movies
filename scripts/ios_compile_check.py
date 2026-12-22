#!/usr/bin/env python3
"""Compile the iOS code the ways CI does and a Mac's `swift test` does not.

Compile the iOS code the ways CI does and a Mac's `swift test` does not.

  1. The APP TARGET, SwiftUI views included, and its XCUITests, with `xcodebuild
     build-for-testing`. `swift test` builds the SwiftPM view of the sources, which leaves out
     every SwiftUI file (Views/, ContentView, KinowoApp — see ios/Package.swift), so a view
     that does not compile passes it. That is how
     an ambiguous SwiftUI initializer compiled locally and failed only in CI (run 35088520259).
     ios.yml's `ui-tests` job builds the same on its macOS runner.

  2. The SwiftPM package on the MAC, test targets included (`swift build --build-tests`), for
     its concurrency diagnostics (below): the macOS-only targets (KinowoAuth, KinowoNetworking
     and their tests) are checked nowhere else.

  3. The SwiftPM package on LINUX, in the same swift:6.2 image ios.yml's `unit-integration`
     job uses. swift-corelibs-foundation is not Apple's Foundation: `Locale.language` exists on
     a Mac and not there, which compiled locally and failed only in CI (run 35431061855).
     Needs Docker; the build directory lives in a named volume, so the second run is incremental.

All three build in the Swift 6 language mode (SWIFT_VERSION = 6.0 in the pbxproj, tools 6.0 in
Package.swift), so complete concurrency checking runs everywhere and a data race is an error; the
check also FAILS on any concurrency WARNING (a `@preconcurrency` import, a Sendable note the
mode keeps as a warning), so the count stays at zero. A file compiled clean is not recompiled by
the next incremental run, so the check sees every file that changed, and every file whose
dependencies' interfaces changed.

Every mode first checks the iOS deployment target: the Xcode project (each build configuration) and
ios/Package.swift's `.iOS(.vN)` must name one floor, or the SwiftPM builds check the sources against a
platform the app does not ship to. IOS_DIR (default ios) points the check at another tree in tests.

Usage: scripts/ios-compile-check.sh [--app-only | --spm-only | --linux-only]
The pre-push hook runs this when a push touches ios/**. Each part is skipped, with a warning,
when its toolchain is missing (no full Xcode, no swift, no Docker daemon) — never silently."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

USAGE = "usage: scripts/ios-compile-check.sh [--app-only | --spm-only | --linux-only]"
SWIFT_IMAGE = "swift:6.2"
# The diagnostics complete concurrency checking emits: Sendable, actor isolation, data races, global mutable state,
# @preconcurrency. Every one of them names one of these.
CONCURRENCY_DIAGNOSTIC = re.compile(r"^/[^ ]+:[0-9]+:[0-9]+: (warning|error): .*([Ss]endable|isolat|[Mm]ain actor|"
                                    r"global actor|concurren|data race|preconcurrency|sending )")
COLOURS = re.compile(r"\x1b\[[0-9;]*m|\x1b\]8;;[^\x1b]*\x1b\\")
LINUX_BUILD = ("mkdir -p /src && tar -xf - -C /src --strip-components=1 && exec swift build --build-tests "
               "--package-path /src --scratch-path /scratch")


def log(text: str) -> None:
    print(f"\033[36m▸\033[0m {text}", flush=True)


def warn(text: str) -> None:
    print(f"\033[33m!\033[0m {text}", file=sys.stderr, flush=True)


@dataclass(frozen=True)
class Checkout:
    """What every step runs through: the files and processes it is handed, the environment, and the checkout's top (the
    directory its commands run in and its relative paths are taken against)."""
    files: Files
    runner: Runner
    env: Mapping[str, str]
    top: str

    def command(self, argv: Sequence[str], log: Optional[str] = None, input: Optional[bytes] = None,
                env: Optional[Mapping[str, str]] = None, loud: bool = False) -> Command:
        """`argv` run in the checkout's top: its output into `log`, `input` on its stdin, `env` its environment, its
        stderr this process's as it comes with `loud` (captured otherwise)."""
        return Command(list(argv), self.env if env is None else env, log=log, input=input, cwd=self.top,
                       stderr_through=loud)

    def answers(self, argv: Sequence[str]) -> bool:
        """Whether a toolchain's version probe answers (its output dropped)."""
        return self.runner.capture(self.command(argv)).code == 0


def concurrency_diagnostics(text: str) -> List[str]:
    """Each concurrency diagnostic in a build log once (a build prints some twice), colours stripped."""
    return sorted({line for line in COLOURS.sub("", text).splitlines() if CONCURRENCY_DIAGNOSTIC.match(line)})


class Outcome(NamedTuple):
    """What one build's log says: the lines shown on stderr, the warnings, and whether it compiled with no concurrency diagnostic."""
    shown: str
    warnings: List[str]
    passed: bool


def build_outcome(code: int, text: str, errors: str, out: str) -> Outcome:
    """The build's exit code and log `text` (kept at `out` unless it passes) judged: a failure shows its lines matching
    `errors`, a concurrency diagnostic its own lines (each at most 40)."""
    if code != 0:
        return Outcome("".join([f"{line}\n" for line in text.splitlines() if re.search(errors, line)][:40]),
                       [f"full log: {out}"], False)
    found = concurrency_diagnostics(text)
    if found:
        return Outcome("".join(f"{line}\n" for line in found[:40]),
                       [f"{len(found)} concurrency diagnostic(s) — fix them (ios/Package.swift says how the checking is set up);"
                        f" full log: {out}"], False)
    return Outcome("", [], True)


def built(checkout: Checkout, what: str, ok: str, errors: str, argv: Sequence[str], stdin: Optional[bytes] = None) -> bool:
    """The command, its output kept aside (in a new file): removed once it compiles with no concurrency diagnostic, kept
    (its path said) and its matching lines shown when it does not."""
    files = checkout.files
    out = files.temporary_file(f"ios-compile-check-{what}.", "", parent=checkout.env.get("TMPDIR") or "/tmp")
    code = checkout.runner.run(checkout.command(argv, log=out, input=stdin))
    outcome = build_outcome(code, files.read_text(out, errors="replace"), errors, out)
    sys.stderr.write(outcome.shown)
    for warning in outcome.warnings:
        warn(warning)
    if outcome.passed:
        files.remove(out)
        log(ok)
    return outcome.passed


def matched_values(text: str, pattern: str, value: Callable[["re.Match[str]"], str]) -> List[str]:
    """What `pattern` reads from each line of `text` that it matches."""
    return [value(m) for m in map(re.compile(pattern).match, text.splitlines()) if m]


def matches(files: Files, path: str, pattern: str, value: Callable[["re.Match[str]"], str]) -> List[str]:
    """What `pattern` reads from each line of the file at `path` that it matches; none when the file is missing."""
    return matched_values(files.read_text_or(path, "", errors="replace"), pattern, value)


def deployment_target(checkout: Checkout) -> bool:
    """The one iOS floor the project's build configurations and the package manifest agree on, or a failure naming
    both."""
    files, directory = checkout.files, os.path.join(checkout.top, checkout.env.get("IOS_DIR") or "ios")
    agree, message = target_verdict(
        matches(files, os.path.join(directory, "Kinowo.xcodeproj", "project.pbxproj"),
                r".*IPHONEOS_DEPLOYMENT_TARGET = ([0-9.]+);", lambda m: m.group(1)),
        matches(files, os.path.join(directory, "Package.swift"), r".*\.iOS\(\.v([0-9]+)\)", lambda m: f"{m.group(1)}.0"))
    (log if agree else warn)(message)
    return agree


def target_verdict(project: List[str], manifest: List[str]) -> Tuple[bool, str]:
    """Whether the project's build configurations (`project`: every target they set) and the package manifest (`manifest`)
    name one and the same iOS floor, with the line saying so or naming both."""
    project_floors = "".join(f"{v} " for v in sorted(set(project)))
    manifest_floors = "\n".join(manifest)
    if not manifest_floors or project_floors != f"{manifest_floors} ":
        return False, (f"iOS deployment targets disagree: project.pbxproj says {project_floors or 'nothing'}, Package.swift "
                       f"{manifest_floors or 'nothing'} — raise both together")
    return True, f"iOS deployment target {manifest_floors} in the project and the package"


def app_build(checkout: Checkout) -> bool:
    if not checkout.answers(["xcodebuild", "-version"]):
        warn("xcodebuild unavailable (no full Xcode selected) — SKIPPED the app-target build.")
        return True
    log("xcodebuild build-for-testing: the Kinowo app target, SwiftUI included, and its XCUITests")
    return built(checkout, "app", "app target compiles", "error:|BUILD FAILED", [
        "xcodebuild", "build-for-testing", "-project", "ios/Kinowo.xcodeproj", "-scheme", "Kinowo", "-destination",
        "generic/platform=iOS Simulator", "-derivedDataPath", "ios/.build/compile-check-derived-data",
        "CODE_SIGNING_ALLOWED=NO"])


def spm_build(checkout: Checkout) -> bool:
    if not checkout.answers(["swift", "--version"]):
        warn("no swift toolchain — SKIPPED the Mac SwiftPM build.")
        return True
    log("swift build --build-tests: the SwiftPM package on this Mac, test targets included")
    return built(checkout, "spm", "the package compiles on the Mac", "error:",
                 ["swift", "build", "--build-tests", "--package-path", "ios"])


def linux_build(checkout: Checkout) -> bool:
    """The sources (tracked and untracked, never ignored: no Mac ios/.build) come in on stdin and are unpacked at
    /src, not mounted: Rancher Desktop's VM keeps a host descriptor for every file and directory a container saw
    through the shared home, the worktree deleted or not (run-script-tests' linux_tree_slot says what that cost). The
    build products in a named volume, so a Linux .build never lands in ios/.build next to the Mac one."""
    if not checkout.answers(["docker", "info"]):
        warn("no Docker daemon — SKIPPED the Linux swift build (CI's unit-integration job still runs it).")
        return True
    log(f"swift build --build-tests on Linux ({SWIFT_IMAGE}, as ios.yml)")
    listed = checkout.runner.capture(checkout.command(
        ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard", "--", "ios"], loud=True))
    tar = checkout.runner.capture(checkout.command(["tar", "--no-xattrs", "--null", "-T", "-", "-cf", "-"],
                                                   input=listed.stdout_bytes, env={**checkout.env, "COPYFILE_DISABLE": "1"}, loud=True))
    if listed.code != 0 or tar.code != 0:
        return False
    return built(checkout, "linux", "the package compiles on Linux", "error:", [
        "docker", "run", "--rm", "-i", "-v", "kinowo-ios-linux6-build:/scratch", SWIFT_IMAGE, "sh", "-c",
        LINUX_BUILD], stdin=tar.stdout_bytes)


MODES: Dict[str, List[Callable[[Checkout], bool]]] = {
    "--app-only": [app_build], "--spm-only": [spm_build], "--linux-only": [linux_build],
    "all": [app_build, spm_build, linux_build]}


def main(argv: List[str], env: Mapping[str, str], runner: Runner) -> int:
    top = tool_git.Git(runner, env, ".").line("rev-parse", "--show-toplevel")
    if not top:
        return 1
    checkout = Checkout(Files.here(), runner, env, top)
    mode = argv[0] if argv else "all"
    if mode not in MODES:
        print(USAGE, file=sys.stderr)
        return 2
    results = [deployment_target(checkout)] + [build(checkout) for build in MODES[mode]]
    return 0 if all(results) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), SubprocessRunner()))
