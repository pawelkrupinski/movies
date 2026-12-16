#!/usr/bin/env python3
"""scripts/ci/py_quality_ratchet.py's own CLI, black-box: `check` applies the migrated tools' strictness (a row past a limit
there is refused whatever the baseline says) and is an error without the list of them."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
from harness.cli_harness import scratch_git, scratch_repo  # noqa: E402
TOOL = os.path.join(HERE, "py_quality_ratchet.py")
BASELINE = "test/resources/py-quality-baseline.tsv"
LIMITS = "".join(f"limit\t{kind}\t10\n" for kind in ("cognitive", "cyclomatic", "inner-defs", "method-lines", "file-lines",
                                                  "copies", "clone-tokens", "cycle", "pyright", "pyright-other")) + \
    "".join(f"limit\t{kind}\t0\n" for kind in ("family", "family-clones", "family-concepts", "family-bypass", "family-over-limit",
                                                "family-drift"))
OVER = LIMITS + "cognitive\tscripts/tool.py:work\t12\n"


class PyQualityRatchetCliTest(unittest.TestCase):
    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        os.makedirs(os.path.join(self.dir.name, "test/resources"))
        self.write(BASELINE, OVER)  # the row is recorded: only strictness can refuse it
        self.write("over.tsv", OVER)

    def write(self, name: str, text: str) -> str:
        path = os.path.join(self.dir.name, name)
        with open(path, "w") as f:
            f.write(text)
        return path

    def check(self, *args: str) -> "subprocess.CompletedProcess[str]":
        return subprocess.run([sys.executable, "-I", "-B", TOOL, "check", "--current", "over.tsv", *args],
                              cwd=self.dir.name, capture_output=True, text=True)

    def test_a_recorded_row_in_a_migrated_tool_is_refused(self) -> None:
        listed = self.write("migrated.txt", "scripts/tool.py\n")
        done = self.check("--migrated", listed)
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("no row is admitted", done.stdout)

    def test_a_recorded_row_in_an_unmigrated_tool_passes(self) -> None:
        listed = self.write("migrated.txt", "scripts/other.py\n")
        done = self.check("--migrated", listed)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)

    def test_check_without_the_migrated_list_is_an_error_never_a_pass(self) -> None:
        done = self.check()
        self.assertEqual(2, done.returncode, done.stdout + done.stderr)
        self.assertIn("--migrated", done.stderr)

    def test_an_unreadable_migrated_list_is_an_error(self) -> None:
        self.assertEqual(2, self.check("--migrated", "no-such.txt").returncode)


class PyQualityRatchetRenameTest(unittest.TestCase):
    """A tool git renamed keeps its baseline rows at its new path when no value rises (the engine is baseline_ratchet's,
    shared with the JS/TS and Scala ratchets)."""

    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.repo = os.path.join(self.dir.name, "repo")
        scratch_repo(self.repo)
        os.makedirs(os.path.join(self.repo, "test/resources"))
        os.makedirs(os.path.join(self.repo, "scripts"))
        self.write(BASELINE, OVER)
        self.write("scripts/tool.py", "".join(f"line_{i} = {i}\n" for i in range(40)))
        scratch_git(self.repo, "add", "-A")
        scratch_git(self.repo, "commit", "-qm", "base")
        scratch_git(self.repo, "mv", "scripts/tool.py", "scripts/renamed.py")
        scratch_git(self.repo, "commit", "-qm", "rename")
        self.write("migrated.txt", "scripts/other.py\n")

    def write(self, name: str, text: str) -> None:
        with open(os.path.join(self.repo, name), "w") as f:
            f.write(text)

    def check(self, current: str) -> "subprocess.CompletedProcess[str]":
        self.write("over.tsv", current)
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        return subprocess.run([sys.executable, "-I", "-B", TOOL, "check", "--current", "over.tsv", "--migrated", "migrated.txt"],
                              cwd=self.repo, env=env, capture_output=True, text=True)

    def test_a_row_follows_its_tool_renamed_at_the_same_value(self) -> None:
        done = self.check(LIMITS + "cognitive\tscripts/renamed.py:work\t12\n")
        # within its carried row; only THE FALL LOCK refuses until the baseline records the re-key
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("UNRECORDED (1 rows)", done.stdout)
        self.assertNotIn("past the limit", done.stdout)

    def test_a_renamed_tools_row_rising_fails(self) -> None:
        done = self.check(LIMITS + "cognitive\tscripts/renamed.py:work\t13\n")
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("past the limit 10 (no baseline row)", done.stdout)


class PyQualityRatchetFamilyTest(unittest.TestCase):
    """A family of implementations (scripts/lib/family_measure/families.py) only falls: a rise is refused, and no trailer admits
    one in the baseline (the owner, 2026-12-15)."""
    FAMILY = LIMITS.replace("limit\tfamily\t0", "limit\tfamily\t20") + "family\tscripts/port.py:Fetch\t30\nfamily-drift\tscripts/port.py:Fetch\t1\n"

    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.repo = scratch_repo(os.path.join(self.dir.name, "repo"))
        os.makedirs(os.path.join(self.repo, "test/resources"))
        self.write(BASELINE, self.FAMILY)
        self.write("migrated.txt", "")
        scratch_git(self.repo, "add", "-A")
        scratch_git(self.repo, "commit", "-qm", "base")
        self.base = scratch_git(self.repo, "rev-parse", "HEAD")

    def write(self, name: str, text: str) -> None:
        with open(os.path.join(self.repo, name), "w") as f:
            f.write(text)

    def check(self, current: str, *args: str) -> "subprocess.CompletedProcess[str]":
        self.write("over.tsv", current)
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        return subprocess.run([sys.executable, "-I", "-B", TOOL, "check", "--current", "over.tsv", "--migrated", "migrated.txt", *args],
                              cwd=self.repo, env=env, capture_output=True, text=True)

    def test_a_family_past_its_row_fails(self) -> None:
        done = self.check(self.FAMILY.replace("Fetch\t30", "Fetch\t31"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("family scripts/port.py:Fetch: 31, past its baseline 30", done.stdout)

    def test_a_family_rise_recorded_under_a_trailer_is_still_refused(self) -> None:
        grown = self.FAMILY.replace("Fetch\t1", "Fetch\t2")
        self.write(BASELINE, grown)
        scratch_git(self.repo, "commit", "-qam", "a second fake\n\nDesign: the fake needs the parser\nCo-Authored-By: A <a@b.c>")
        done = self.check(grown, "--range", f"{self.base}..HEAD")
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("no trailer admits a rise", done.stdout)
        self.assertIn("family-drift scripts/port.py:Fetch raised 1 -> 2", done.stdout)

    def test_a_new_family_within_the_limit_must_be_recorded(self) -> None:
        """Every family is frozen (2026-12-15), not only those past family-score: a measured one the baseline lacks is unrecorded."""
        done = self.check(self.FAMILY + "family\tscripts/other.py:Sink\t12\nfamily-concepts\tscripts/other.py:Sink\t1\n")
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("UNRECORDED", done.stdout)
        self.assertIn("family scripts/other.py:Sink new at 12", done.stdout)
        self.assertNotIn("past the limit", done.stdout)

    def test_a_recorded_family_within_the_limit_passes_and_its_rise_is_refused(self) -> None:
        small = LIMITS.replace("limit\tfamily\t0", "limit\tfamily\t20") + "family\tscripts/port.py:Fetch\t12\nfamily-concepts\tscripts/port.py:Fetch\t1\n"
        self.write(BASELINE, small)
        scratch_git(self.repo, "commit", "-qam", "a small family")
        done = self.check(small)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)
        done = self.check(small.replace("Fetch\t12", "Fetch\t15"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("family scripts/port.py:Fetch: 15, past its baseline 12", done.stdout)

    def test_a_new_family_past_the_limit_is_refused_outright(self) -> None:
        done = self.check(self.FAMILY + "family\tscripts/other.py:Sink\t21\n")
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("family scripts/other.py:Sink: 21, past the limit 20 (no baseline row)", done.stdout)

    def test_a_family_gone_is_unrecorded_until_the_baseline_drops_it(self) -> None:
        done = self.check(LIMITS)
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("UNRECORDED", done.stdout)
        self.assertIn("family scripts/port.py:Fetch 30 -> within the limit", done.stdout)

    def test_a_migrated_tool_s_recorded_family_is_no_strict_violation(self) -> None:
        """A migrated tool has no row past a limit, but a family is frozen by its own rows (smell components rise from 0 and all)."""
        self.write("migrated.txt", "scripts/port.py\n")
        done = self.check(self.FAMILY)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)


class PyQualityNewCodeTest(PyQualityRatchetFamilyTest):
    """THE NEW-CODE RULE (the owner, 2026-12-16: "fix all or exempt with reason"): no trailer -- `Complexity:`, `Typing:` included
    -- adds a row to the baseline; a key kept on purpose is a dated row of quality-exceptions.tsv, held to its limit."""

    def test_a_trailer_no_longer_admits_a_complexity_or_annotation_debt_row(self) -> None:
        for row, trailer in (("cognitive\tscripts/tool.py:main\t14\n", "Complexity: the one state machine"),
                             ("pyright\tscripts/tool.py\t13\n", "Typing: the json module's untyped answers")):
            with self.subTest(trailer=trailer):
                grown = self.FAMILY + row
                self.write(BASELINE, grown)
                scratch_git(self.repo, "commit", "-qam", f"a rise\n\n{trailer}\nCo-Authored-By: A <a@b.c>")
                done = self.check(grown, "--range", "HEAD~1..HEAD")
                self.assertEqual(1, done.returncode, done.stdout + done.stderr)
                self.assertIn("no trailer admits a rise", done.stdout)
                self.write(BASELINE, self.FAMILY)
                scratch_git(self.repo, "commit", "-qam", "back")

    def test_a_quality_exception_row_holds_the_key_to_its_limit(self) -> None:
        self.write("test/resources/quality-exceptions.tsv",
                   "pyright\tscripts/tool.py\t2026-12-16\tjson reader: decodes the untyped answers of the json module\t13\n")
        self.assertEqual(0, self.check(self.FAMILY + "pyright\tscripts/tool.py\t13\n").returncode)
        done = self.check(self.FAMILY + "pyright\tscripts/tool.py\t14\n")
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("past its exemption's limit 13", done.stdout)

if __name__ == "__main__":
    unittest.main()
