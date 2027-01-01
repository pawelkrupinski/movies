#!/usr/bin/env python3
"""killer_first: the recorded killer alone kills its mutant; whatever it cannot decide goes to the whole suite."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

TOOL = os.path.join(os.path.dirname(os.path.abspath(__file__)), "killer_first.py")
SUITE = '''import os, unittest
class Ratchet(unittest.TestCase):
    def ran(self, name):
        open(os.environ["RAN"], "a").write(name + " ")
    def test_a_slow(self): self.ran("a")
    def test_b_kills(self):
        self.ran("b")
        self.assertNotEqual("killed", os.environ["MUTANT"])
unittest.main()
'''
MUTANT = "a check never fails"


class KillerFirstTest(unittest.TestCase):
    def setUp(self) -> None:
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.suite, self.killers, self.ran = (os.path.join(scratch.name, n) for n in ("suite.py", "killers.tsv", "ran"))
        self.write(self.suite, SUITE)

    def write(self, path: str, text: str) -> None:
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)

    def run_mutant(self, rows: str, mutant: str = "killed") -> "tuple[int, str, str]":
        self.write(self.killers, rows)
        self.write(self.ran, "")
        done = subprocess.run([sys.executable, TOOL, self.suite, self.killers, MUTANT], stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, text=True, env=dict(os.environ, RAN=self.ran, MUTANT=mutant))
        with open(self.ran, encoding="utf-8") as f:
            return done.returncode, done.stdout, f.read().strip()

    def test_the_recorded_killer_is_the_only_test_run(self) -> None:
        code, out, ran = self.run_mutant(f"# mutant\tkiller\n{MUTANT}\tRatchet.test_b_kills\n")
        self.assertEqual((1, "b"), (code, ran))
        self.assertIn("FAILED (failures=1)\n", out)
        self.assertNotIn("killer:", out)

    def test_a_mutant_without_a_row_takes_the_whole_suite_and_says_its_killer(self) -> None:
        code, out, ran = self.run_mutant("")
        self.assertEqual((1, "a b"), (code, ran))
        self.assertIn(f"killer: {MUTANT}\tRatchet.test_b_kills\n", out)

    def test_a_row_naming_a_test_the_suite_lost_kills_nothing(self) -> None:
        for gone in ("Ratchet.test_gone", "Gone.test_b_kills"):
            code, _, ran = self.run_mutant(f"{MUTANT}\t{gone}\n", mutant="survives")
            self.assertEqual((0, "a b"), (code, ran), gone)

    def test_a_killer_that_passes_leaves_the_verdict_to_the_whole_suite(self) -> None:
        code, _, ran = self.run_mutant(f"{MUTANT}\tRatchet.test_a_slow\n")
        self.assertEqual((1, "a a b"), (code, ran))
        code, out, _ = self.run_mutant(f"{MUTANT}\tRatchet.test_b_kills\n", mutant="survives")
        self.assertEqual(0, code)
        self.assertIn("\nOK\n", out)


if __name__ == "__main__":
    unittest.main()
