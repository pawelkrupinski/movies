#!/usr/bin/env python3
"""THE SPLIT CREDIT, end to end (design_check.py check over a repository git makes; splits.py's rule): a module split
into a leaf piece raises an importer's fan-out past the limit -- the commit carrying `Coupling: split of <X> into <A>`
passes, re-freezing the row; the same commit without the trailer fails; an importer that also gained an unrelated
collaborator fails although the commit carries the split trailer."""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from typing import Mapping

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
CORE = os.environ.get("DESIGN_RULES_UNDER_TEST") or HERE
sys.path.insert(0, os.path.join(ROOT, "scripts", "lib"))
from harness import cli_harness  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

CO = "Co-Authored-By: A <a@b.c>"
HELPERS = [f"h{n}" for n in range(8)]   # eight collaborators every importer uses: with core, at the limit of 9
CORE_BEFORE = "import subprocess\n\nHOME = '/h'\n\n\ndef run_git(a):\n    return subprocess.run(a)\n\n\ndef keep(a):\n    return subprocess.run(a)\n"
CORE_AFTER = "import subprocess\n\n\ndef keep(a):\n    return subprocess.run(a)\n"
CALLS = "    gitrepo.run_git(gitrepo.HOME)\n    core.keep(2)\n"
GITREPO = "import subprocess\n\nHOME = '/h'\n\n\ndef run_git(a):\n    return subprocess.run(a)\n"
CLOCK = "import time\n\n\ndef now():\n    return time.time()\n"
NET = "import subprocess\n\n\ndef get(u):\n    return subprocess.run(u)\n"


def user(*modules: str, calls: str) -> str:
    return "".join(f"import {m}\n" for m in [*HELPERS, *modules]) + "\n\ndef go():\n" + "".join(
        f"    {h}.f()\n" for h in HELPERS) + calls


class SplitCreditTest(unittest.TestCase):
    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.root = os.path.join(self.dir.name, "repo")
        os.makedirs(os.path.join(self.root, "test", "resources"))
        shutil.copy(os.path.join(ROOT, "test/resources/design-rules.tsv"), os.path.join(self.root, "test/resources"))
        with open(os.path.join(self.root, "test/resources/design-rules.tsv"), "a") as f:
            f.write("adapter\tpy\tscripts/lib/gitrepo.py\tprocess\n")  # the new piece: the git leaf adapter
        self.env = cli_harness.isolated_env(os.environ)
        self.git = tool_git.Git(tool_process.SubprocessRunner(), self.env, self.root)
        self.git.text("init", "-q", "-b", "main")
        files = {f"scripts/lib/{h}.py": "import subprocess\n\n\ndef f():\n    return subprocess.run(['x'])\n" for h in HELPERS}
        files.update({"scripts/lib/core.py": CORE_BEFORE, "scripts/lib/net.py": NET,
                      "scripts/user.py": user("core", calls="    core.run_git(core.HOME)\n    core.keep(2)\n")})
        self.base = self.commit(files, "base")

    def design(self, *args: str) -> "subprocess.CompletedProcess[str]":
        return subprocess.run([sys.executable, "-B", os.path.join(CORE, "design_check.py"), *args, "--root", self.root],
                              env=self.env, capture_output=True, text=True, timeout=300)

    def commit(self, files: Mapping[str, str], message: str) -> str:
        for path, text in files.items():
            full = os.path.join(self.root, path)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, "w", encoding="utf-8") as f:
                f.write(text)
        self.git.text("add", "-A")  # the measure reads tracked files only
        done = self.design("update")  # a rise is recorded too, said and exit 1 (baseline_ratchet.say_rises)
        self.assertIn(done.returncode, (0, 1), done.stdout + done.stderr)
        self.assertEqual(done.returncode == 1, "RISES RECORDED" in done.stderr, done.stdout + done.stderr)
        self.git.text("add", "-A")
        self.git.text("commit", "-q", "-F", "-", input=message)
        return self.git.text("rev-parse", "HEAD").strip()

    def check(self, head: str) -> "subprocess.CompletedProcess[str]":
        return self.design("check", "--languages", "py", "--range", f"{self.base}..{head}")

    def split(self, message: str, calls: str = CALLS, *extra: str) -> str:
        return self.commit({"scripts/lib/core.py": CORE_AFTER, "scripts/lib/gitrepo.py": GITREPO,
                            "scripts/user.py": user("core", "gitrepo", *extra, calls=calls)}, message)

    def test_the_split_trailer_admits_and_refreezes_the_importers_rise(self) -> None:
        head = self.split(f"split core\n\nCoupling: split of scripts/lib/core.py into scripts/lib/gitrepo.py\n{CO}\n")
        done = self.check(head)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)
        with open(os.path.join(self.root, "test/resources/design-baseline.tsv")) as f:
            self.assertIn("fanout\tscripts/user.py\t10\n", f.read())

    def test_a_constant_the_importer_read_from_the_original_is_credited_in_the_piece(self) -> None:
        # setUp's importer reads core.HOME; the split moves HOME to gitrepo and the importer reads it there
        head = self.split(f"split core\n\nCoupling: split of scripts/lib/core.py into scripts/lib/gitrepo.py\n{CO}\n")
        done = self.check(head)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)

    def test_a_constant_born_in_the_piece_is_not_credited(self) -> None:
        head = self.commit({"scripts/lib/core.py": CORE_AFTER, "scripts/lib/gitrepo.py": GITREPO + "NEW = 1\n",
                            "scripts/user.py": user("core", "gitrepo", calls=CALLS.replace("HOME", "NEW"))},
                           f"split core\n\nCoupling: split of scripts/lib/core.py into scripts/lib/gitrepo.py\n{CO}\n")
        done = self.check(head)
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("reads NEW from scripts/lib/gitrepo.py", done.stdout)

    def test_the_same_split_without_the_trailer_fails(self) -> None:
        done = self.check(self.split(f"split core\n\n{CO}\n"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("fanout scripts/user.py raised <=9 -> 10", done.stdout)

    def test_an_importer_gaining_an_unrelated_collaborator_fails_under_the_split_trailer(self) -> None:
        head = self.split(f"split core\n\nCoupling: split of scripts/lib/core.py into scripts/lib/gitrepo.py\n{CO}\n",
                          CALLS + "    net.get(3)\n", "net")
        done = self.check(head)
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("scripts/user.py gained scripts/lib/net.py, no piece of scripts/lib/core.py", done.stdout)

    def test_a_plain_coupling_trailer_no_longer_admits_the_importers_rise(self) -> None:
        """THE NEW-CODE RULE (the owner, 2026-12-16): only a proven split raises a Coupling kind; the `Coupling: <why>` that used
        to admit a new fan-out row admits none."""
        done = self.check(self.split(f"split core\n\nCoupling: the importer needs the git leaf too\n{CO}\n"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("no `Coupling: <why>` trailer", done.stdout)
        self.assertIn("fanout scripts/user.py raised <=9 -> 10", done.stdout)

    def effect_in(self, message: str) -> str:
        """A commit adding a clock read to a new tool, its baseline row written by hand: update refuses to record it."""
        with open(os.path.join(self.root, "scripts/clock.py"), "w", encoding="utf-8") as f:
            f.write(CLOCK)
        self.git.text("add", "-A")
        refused = self.design("update")
        self.assertEqual(1, refused.returncode, refused.stdout + refused.stderr)
        self.assertIn("refusing to record a rise", refused.stderr)
        with open(os.path.join(self.root, "test/resources/design-baseline.tsv"), "a") as f:
            f.write("effect\tscripts/clock.py\t1\n")
        self.git.text("add", "-A")
        self.git.text("commit", "-q", "-F", "-", input=message)
        return self.git.text("rev-parse", "HEAD").strip()

    def test_a_design_trailer_no_longer_admits_a_new_effect_row(self) -> None:
        done = self.check(self.effect_in(f"a clock\n\nDesign: the tool reads the clock itself\n{CO}\n"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("no trailer admits a rise", done.stdout)
        self.assertIn("effect scripts/clock.py raised", done.stdout)

    def test_a_new_effect_is_admitted_by_a_specific_exemption_row_and_refused_with_a_generic_one(self) -> None:
        for why, passes in (("clock adapter: the one module the tools read wall time through, handed to every caller", True),
                            ("needed for now", False)):
            with self.subTest(why=why):
                for path, text in (("scripts/clock.py", CLOCK),
                                   ("test/resources/design-exemptions.tsv", f"effect\tscripts/clock.py\t2026-12-16\t{why}\t1\n")):
                    with open(os.path.join(self.root, path), "w", encoding="utf-8") as f:
                        f.write(text)
                self.git.text("add", "-A")
                self.git.text("commit", "-q", "-F", "-", input=f"a clock\n\nDesign: the clock adapter\n{CO}\n")
                done = self.check(self.git.text("rev-parse", "HEAD").strip())
                self.assertEqual(0 if passes else 1, done.returncode, done.stdout + done.stderr)
                self.assertNotIn("effect\tscripts/clock.py", self.baseline())

    def baseline(self) -> str:
        with open(os.path.join(self.root, "test/resources/design-baseline.tsv"), encoding="utf-8") as f:
            return f.read()

    def two_importers(self) -> str:
        """setUp's pair, and a second (core2 / gitrepo2 / user2), both importers at the limit: the new base."""
        with open(os.path.join(self.root, "test/resources/design-rules.tsv"), "a") as f:
            f.write("adapter\tpy\tscripts/lib/gitrepo2.py\tprocess\nadapter\tpy\tscripts/lib/core2.py\tprocess\n")
        self.base = self.commit({"scripts/lib/core2.py": CORE_BEFORE.replace("run_git", "run_git2").replace("HOME", "HOME2"),
                                 "scripts/user2.py": user("core2", calls="    core2.run_git2(core2.HOME2)\n    core2.keep(2)\n")},
                                "second pair")
        return self.base

    def second_split(self, extra_calls: str = "", *extra: str) -> dict:
        return {"scripts/lib/core2.py": CORE_AFTER, "scripts/lib/gitrepo2.py": GITREPO.replace("run_git", "run_git2").replace("HOME", "HOME2"),
                "scripts/user2.py": user("core2", "gitrepo2", *extra, calls="    gitrepo2.run_git2(gitrepo2.HOME2)\n    core2.keep(2)\n" + extra_calls)}

    def two_splits(self, extra_calls: str = "", *extra: str) -> str:
        files = {"scripts/lib/core.py": CORE_AFTER, "scripts/lib/gitrepo.py": GITREPO,
                 "scripts/user.py": user("core", "gitrepo", calls=CALLS), **self.second_split(extra_calls, *extra)}
        return self.commit(files, "split both\n\nCoupling: split of scripts/lib/core.py into scripts/lib/gitrepo.py\n"
                           f"Coupling: split of scripts/lib/core2.py into scripts/lib/gitrepo2.py\n{CO}\n")

    def test_two_splits_in_one_commit_each_excuse_their_own_importer(self) -> None:
        self.two_importers()
        done = self.check(self.two_splits())
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)

    def test_a_rise_neither_of_two_splits_excuses_is_still_refused(self) -> None:
        self.two_importers()
        done = self.check(self.two_splits("    net.get(3)\n", "net"))
        self.assertEqual(1, done.returncode, done.stdout + done.stderr)
        self.assertIn("scripts/user2.py gained scripts/lib/net.py", done.stdout)


if __name__ == "__main__":
    unittest.main()
