#!/usr/bin/env python3
"""Cut a mobile release: one version, one branch, both platforms.

  scripts/mobile-release.sh 1.1.0     # bump, sync both projects, branch + commit
  scripts/mobile-release.sh 1.1.0 --here  # same, but commit on the current HEAD
                                      # (mobile-ship.sh, which pushes it to main itself)
  scripts/mobile-release.sh --sync    # just re-sync both projects to the current
                                      # mobile-version.txt (no branch, no commit)
  scripts/mobile-release.sh --show    # print what each side currently says

/mobile-version.txt is the single source of truth. Android reads it directly at
configuration time; the iOS project cannot read a file, so its MARKETING_VERSION
and CURRENT_PROJECT_VERSION are written into project.pbxproj here. That asymmetry
is the whole reason this script exists -- without it the two stores drift the
first time someone bumps one and forgets the other, and there is no build error
to catch it.

ONE branch covers both platforms (release/mobile-<version>): they ship the same
version from the same commit, so two branches would only create a way for them to
disagree.

The build NUMBER (Android versionCode, iOS CURRENT_PROJECT_VERSION) is derived,
never hand-set: major*10000 + minor*100 + patch. Monotonic for any sane version
and readable back -- 10400 is 1.4.0. CI still overrides Android's with the run
number (KINOWO_VERSION_CODE), because Play rejects a re-used code and a rebuild of
the same version needs a fresh one.
Tests: scripts/mobile_release_test.py."""
from __future__ import annotations

import os
import re
import sys
from typing import Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from mobile.store_screenshots_common import Died, Output  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402

REPO_ROOT = os.path.dirname(HERE)
PBXPROJ = os.path.join(REPO_ROOT, "ios", "Kinowo.xcodeproj", "project.pbxproj")
VERSION_FILE = os.path.join(REPO_ROOT, "mobile-version.txt")
COMMIT_MESSAGE = """Release mobile {version}

Both stores ship this one version: Android reads mobile-version.txt at
configuration time, the Xcode project is synced from it here."""


def usage() -> str:
    return "\n" + (__doc__ or "").split("\nTests:")[0] + "\n"


def valid_version(version: str) -> bool:
    """Dotted numerics only. A version that is not purely numeric would still build but would break the derived build
    number and the server-side gate comparison."""
    return bool(re.fullmatch(r"[0-9.]*", version)) and bool(version) and not version.endswith(".") \
        and bool(version.split(".")[0])


def version_code(version: str) -> int:
    """major*10000 + minor*100 + patch, missing components read as 0 (so "1.0" is 10000). Mirrors the same arithmetic in
    android/app/build.gradle.kts and models.ClientVersion."""
    major, minor, patch = (int(part or 0) for part in (version.split(".") + ["0", "0"])[:3])
    return major * 10000 + minor * 100 + patch


class Release:
    def __init__(self, files: tool_files.Files, git: tool_git.Git, out: Output) -> None:
        self.files, self.git, self.out = files, git, out

    def current_version(self) -> str:
        return self.files.read_text(VERSION_FILE).replace("\n", "")

    def project_value(self, key: str) -> str:
        for line in self.files.read_text_or(PBXPROJ, "").splitlines():
            if f"{key} = " in line:
                return re.sub(";.*", "", re.sub(".*= *", "", line))
        return ""

    def sync_ios(self, version: str) -> None:
        """Write the version into EVERY build configuration in the Xcode project. Every occurrence, not the first:
        Debug and Release each carry their own copy, and syncing only one is how a release ships a stale Release version."""
        code = version_code(version)
        if not self.files.is_file(PBXPROJ):
            raise self.out.die(f"no Xcode project at {PBXPROJ}")
        text = re.sub(r"MARKETING_VERSION = [^;]+;", f"MARKETING_VERSION = {version};", self.files.read_text(PBXPROJ))
        text = re.sub(r"CURRENT_PROJECT_VERSION = [^;]+;", f"CURRENT_PROJECT_VERSION = {code};", text)
        self.files.write_text(PBXPROJ, text)
        self.out.ok(f"iOS → MARKETING_VERSION {version}, CURRENT_PROJECT_VERSION {code}")

    def show(self) -> None:
        version = self.current_version()
        print(f"  {'mobile-version.txt':<28} {version}")
        print(f"  {'android versionName':<28} {version} (derived {version_code(version)})")
        print(f"  {'ios MARKETING_VERSION':<28} {self.project_value('MARKETING_VERSION')}")
        print(f"  {'ios CURRENT_PROJECT_VERSION':<28} {self.project_value('CURRENT_PROJECT_VERSION')}")

    def check(self, version: str, here: bool) -> str:
        """The refusals before any change: the version, and the branch and tree it would be cut on. The branch it will make."""
        if not valid_version(version):
            raise self.out.die(f"'{version}' is not a dotted numeric version (e.g. 1.1.0)")
        current = self.current_version()
        if version == current:
            raise self.out.die(f"already on {version} — nothing to release")
        # Refuse to go backwards: Play rejects a lower versionCode outright, and the App Store rejects a lower
        # marketing version, so catching it here beats finding out at upload.
        if version_code(version) <= version_code(current):
            raise self.out.die(f"{version} is not newer than the current {current}")
        branch = f"release/mobile-{version}"
        if not here and self.git.ok("rev-parse", "--verify", "--quiet", branch, quiet=True):
            raise self.out.die(f"{branch} already exists — delete it or pick another version")
        if (self.git.out("status", "--porcelain") or "").strip():
            raise self.out.die("working tree is dirty; commit or stash before cutting a release")
        return branch

    def cut(self, version: str, here: bool) -> None:
        branch = self.check(version, here)
        self.out.say(f"{self.current_version()} → {version}")
        if not here:
            self.git.text("checkout", "-q", "-b", branch)
        self.files.write_text(VERSION_FILE, version + "\n")
        self.sync_ios(version)
        self.out.ok(f"android → versionName {version} (reads mobile-version.txt at build time)")
        self.git.text("add", "mobile-version.txt", "ios/Kinowo.xcodeproj/project.pbxproj")
        self.git.text("commit", "-q", "-m", COMMIT_MESSAGE.format(version=version))
        sha = (self.git.line("rev-parse", "--short", "HEAD") or "").strip()
        self.out.ok(f"committed on {sha}" if here else f"branch {branch}, committed")
        print()
        self.show()


def main(argv: Sequence[str], env: Mapping[str, str], files: tool_files.Files) -> int:
    release = Release(files, tool_git.Git(tool_git.shared_runner(), env, REPO_ROOT), Output(env.get("NOISE", ""), files))
    first = argv[0] if argv else ""
    try:
        if first == "--show":
            release.show()
        elif first == "--sync":
            release.sync_ios(release.current_version())
            release.out.ok(f"both platforms now on {release.current_version()}")
        elif first in ("-h", "--help", ""):
            print(usage(), end="")
        else:
            release.cut(first, len(argv) > 1 and argv[1] == "--here")
    except Died:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_files.Files.here()))
