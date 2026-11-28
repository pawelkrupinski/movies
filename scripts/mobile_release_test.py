#!/usr/bin/env python3
"""scripts/mobile-release.sh, black-box (cli_harness): the one thing this mechanism exists for -- that Play and the App
Store ship the SAME version. Nothing in either build fails when they disagree, so the checks are here: the derived
build number (major*10000 + minor*100 + patch), the versions the tool refuses, the two stores agreeing in this very
repository, and --here / branch releases run in a scratch repository (never this checkout). The same cases hold the
shell tool and its Python rewrite. Run: python3 scripts/mobile_release_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

ROOT = cli_harness.ROOT
PBXPROJ = "ios/Kinowo.xcodeproj/project.pbxproj"
# Kinowo and KinowoUITests each carry a Debug and a Release copy of both keys.
CONFIGURATION = "\t\t\t\tCURRENT_PROJECT_VERSION = 900;\n\t\t\t\tMARKETING_VERSION = 0.9.0;\n"
PROJECT = "// !$*UTF8*$!\n" + CONFIGURATION * 4
TOOLS = ("scripts/mobile-release.sh", "scripts/mobile_release.py", "scripts/log.sh")


class MobileReleaseTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        self.release = self.path("repo", "scripts", "mobile-release.sh")
        self.checkout("0.9.0")

    def checkout(self, version: str) -> None:
        """A scratch repository holding the tool, mobile-version.txt and a project of that version, one commit."""
        repo = self.repo("repo", "-b", "main")
        self.sandbox("repo", *[t for t in TOOLS if os.path.exists(os.path.join(ROOT, t))])
        self.write("repo/mobile-version.txt", version + "\n")
        self.write("repo/" + PBXPROJ, PROJECT)
        self.commit_tree(repo, "base")
        self.git(repo, "tag", "base")

    def reset(self) -> None:
        self.git(self.path("repo"), "checkout", "-q", "-f", "main")
        self.git(self.path("repo"), "reset", "-q", "--hard", "base")

    def cut(self, *args: str) -> cli_harness.Done:
        return self.run_tool(*args, tool=self.release, cwd=self.path("repo"))

    def project(self) -> str:
        return self.read("repo/" + PBXPROJ)

    def test_a_release_branches_bumps_syncs_every_configuration_and_commits(self) -> None:
        done = self.cut("1.10.2")
        self.assertEqual(0, done.code, done.output)
        repo = self.path("repo")
        self.assertEqual("release/mobile-1.10.2", self.git(repo, "rev-parse", "--abbrev-ref", "HEAD"))
        self.assertEqual("Release mobile 1.10.2", self.git(repo, "log", "-1", "--format=%s"))
        self.assertEqual("1.10.2", self.read("repo/mobile-version.txt").strip())
        self.assertEqual(4, self.project().count("MARKETING_VERSION = 1.10.2;"))
        self.assertEqual(4, self.project().count("CURRENT_PROJECT_VERSION = 11002;"))
        self.assertEqual("", self.git(repo, "status", "--porcelain"))
        self.assertIn("branch release/mobile-1.10.2, committed", done.stdout)

    def test_here_commits_on_head_cutting_no_branch(self) -> None:
        repo = self.path("repo")
        self.git(repo, "checkout", "-q", "--detach")
        done = self.cut("99.0.0", "--here")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("99.0.0", self.read("repo/mobile-version.txt").strip())
        self.assertEqual("Release mobile 99.0.0", self.git(repo, "log", "-1", "--format=%s"))
        self.assertEqual("HEAD", self.git(repo, "rev-parse", "--abbrev-ref", "HEAD"))
        self.assertEqual("", self.git(repo, "branch", "--list", "release/*"))
        self.assertEqual("", self.git(repo, "status", "--porcelain"))

    def test_the_build_number_is_derived_and_a_later_version_never_derives_a_lower_one(self) -> None:
        for version, code in (("0.9.1", "901"), ("1.0", "10000"), ("10", "100000")):
            self.reset()
            self.assertEqual(0, self.cut(version, "--here").code, version)
            self.assertIn(f"CURRENT_PROJECT_VERSION = {code};", self.project(), version)
        self.reset()
        self.assertEqual(0, self.cut("0.10.0", "--here").code)
        self.assertIn("CURRENT_PROJECT_VERSION = 1000;", self.project())

    def test_sync_rewrites_the_project_to_the_current_version_without_a_commit(self) -> None:
        self.write("repo/mobile-version.txt", "1.4.0\n")
        self.git(self.path("repo"), "commit", "-q", "-am", "move version")
        done = self.cut("--sync")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(4, self.project().count("CURRENT_PROJECT_VERSION = 10400;"))
        self.assertIn("both platforms now on 1.4.0", done.stdout)
        self.assertNotEqual("", self.git(self.path("repo"), "status", "--porcelain"))

    def test_show_says_what_each_side_currently_says(self) -> None:
        done = self.cut("--show")
        self.assertEqual(0, done.code, done.output)
        self.assertRegex(done.stdout, r"mobile-version\.txt\s+0\.9\.0")
        self.assertRegex(done.stdout, r"android versionName\s+0\.9\.0 \(derived 900\)")
        self.assertRegex(done.stdout, r"ios MARKETING_VERSION\s+0\.9\.0")
        self.assertRegex(done.stdout, r"ios CURRENT_PROJECT_VERSION\s+900")

    def test_a_version_that_is_not_dotted_numeric_is_refused(self) -> None:
        for bad in ("1.2.beta", "v1.0", "1.0.", "abc", ".5"):
            done = self.cut(bad, "--here")
            self.assertEqual(1, done.code, bad)
            self.assertIn(f"'{bad}' is not a dotted numeric version (e.g. 1.1.0)", done.stderr)

    def test_the_same_version_an_older_one_an_existing_branch_and_a_dirty_tree_are_refused(self) -> None:
        self.assertIn("already on 0.9.0 — nothing to release", self.cut("0.9.0").stderr)
        self.assertIn("0.8.0 is not newer than the current 0.9.0", self.cut("0.8.0").stderr)
        self.git(self.path("repo"), "branch", "release/mobile-1.1.0")
        self.assertIn("release/mobile-1.1.0 already exists — delete it or pick another version", self.cut("1.1.0").stderr)
        self.write("repo/stray.txt", "x\n")
        done = self.cut("1.2.0")
        self.assertEqual(1, done.code)
        self.assertIn("working tree is dirty; commit or stash before cutting a release", done.stderr)

    def test_no_arguments_print_the_usage(self) -> None:
        done = self.cut()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("Cut a mobile release: one version, one branch, both platforms.", done.stdout)
        self.assertIn("scripts/mobile-release.sh --show", done.stdout)


class TheTwoStoresAgreeTest(unittest.TestCase):
    """The actual guard, on this repository: mobile-version.txt is the source of truth; iOS carries a copy because an
    Xcode project cannot read a file, so the copy must match, and Android must READ the file."""

    def read(self, relative: str) -> str:
        with open(os.path.join(ROOT, relative)) as f:
            return f.read()

    def test_ios_carries_the_shared_version_and_its_derived_build_number(self) -> None:
        version = self.read("mobile-version.txt").strip()
        major, minor, patch = (version.split(".") + ["0", "0"])[:3]
        code = int(major) * 10000 + int(minor) * 100 + int(patch)
        project = self.read(PBXPROJ)
        self.assertIn(f"MARKETING_VERSION = {version};", project)
        self.assertIn(f"CURRENT_PROJECT_VERSION = {code};", project)

    def test_the_version_check_bites_on_a_drifted_or_a_missing_entry(self) -> None:
        check, version_file = os.path.join(ROOT, "scripts/mobile-version-check.sh"), os.path.join(ROOT, "mobile-version.txt")
        version = self.read("mobile-version.txt").strip()
        self.assertEqual(0, subprocess.run([check], capture_output=True).returncode)
        needle = f"MARKETING_VERSION = {version};"
        drifted = self.read(PBXPROJ).replace(needle, "MARKETING_VERSION = 0.0.1;", 1)
        missing = self.read(PBXPROJ).replace(needle, "", 1)
        for text in (drifted, missing):
            with self.subTest(text=text[:0]):
                scratch = os.path.join(os.environ.get("TMPDIR", "/tmp"), "mobile-release-test.pbxproj")
                with open(scratch, "w") as f:
                    f.write(text)
                try:
                    self.assertEqual(1, subprocess.run([check, version_file, scratch], capture_output=True).returncode)
                finally:
                    os.remove(scratch)

    def test_android_reads_the_file_rather_than_carrying_its_own_literal(self) -> None:
        gradle = self.read("android/app/build.gradle.kts")
        self.assertEqual(1, gradle.count("versionName = mobileVersion"))
        self.assertEqual(0, sum(1 for line in gradle.splitlines() if 'versionName = "' in line))
        self.assertEqual(1, gradle.count('rootProject.file("../mobile-version.txt")'))


if __name__ == "__main__":
    unittest.main()
