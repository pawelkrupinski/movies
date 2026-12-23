#!/usr/bin/env python3
"""THE COUPLING EXEMPTIONS' CHECK FAILS CLOSED, proved by mutation (data_tables_mutation_test.py's model): each mutant below is
scripts/design-rules/ and scripts/ci/ with ONE check of coupling_exemptions.py (the exception model it asks is the shared library's, held by its tests),
or of the `Coupling: exempt` trailer rule (coupling_exemption_history.py) taken out, and
coupling_exemptions_test.py must FAIL against every one. A mutant is applied by exact text; a mutant whose text is not in its
file exactly once fails this test too (re-aim it). The mutated copy runs beside a link to the real scripts/lib."""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(SCRIPTS, "lib"))
from harness import mutant_verdict  # noqa: E402
TEST = os.path.join(HERE, "coupling_exemptions_test.py")
# name -> (file under scripts/, exact text in it, what replaces it)
MUTANTS: Dict[str, Tuple[str, str, str]] = {
    "the exception model is not asked": ("design-rules/coupling_exemptions.py", "    return exemptions.refusals(TABLE, text, {}, ranges, judged=nothing_measured)", "    return []"),
    "the table never fails": ("design-rules/coupling_exemptions.py", "    if not holds(found, unadmitted):", "    if False:"),
    "a row needs no exempt trailer": ("ci/coupling_exemption_history.py", "    if reason is None:", "    if False:"),
    "the trailer reason is not linted": ("ci/coupling_exemption_history.py", 'return [f"{where}: its trailer\'s reason ({reason!r}): {p}" for p in reason_problems(pattern, reason)]', "return []"),
    "an unadmitted row never fails": ("ci/coupling_exemption_history.py", "    return bool(unadmitted)", "    return False"),
}


def scratch_core(root: str) -> str:
    """A copy of scripts/design-rules and scripts/ci (the mutable ones) beside links to scripts/lib, scripts/ratchets_lib and vendor/."""
    scripts = os.path.join(root, "scripts")
    os.makedirs(scripts)
    for name in ("design-rules", "ci"):
        shutil.copytree(os.path.join(SCRIPTS, name), os.path.join(scripts, name), ignore=shutil.ignore_patterns("__pycache__"))
    os.symlink(os.path.join(SCRIPTS, "lib"), os.path.join(scripts, "lib"))
    os.symlink(os.path.join(SCRIPTS, "ratchets_lib"), os.path.join(scripts, "ratchets_lib"))  # the shared library's path...
    os.symlink(os.path.join(os.path.dirname(SCRIPTS), "vendor"), os.path.join(root, "vendor"))  # ...and the library it enables
    return scripts


def mutate(scripts: str, path: str, old: str, new: str) -> None:
    full = os.path.join(scripts, path)
    with open(full, encoding="utf-8") as f:
        text = f.read()
    if text.count(old) != 1:
        raise AssertionError(f"mutant text not in {path} exactly once: {old!r}")
    with open(full, "w", encoding="utf-8") as f:
        f.write(text.replace(old, new))


def run_test(scripts: str) -> Tuple[int, str]:
    env = {**os.environ, "COUPLING_EXEMPTIONS_UNDER_TEST": os.path.join(scripts, "design-rules", "coupling_exemptions.py")}
    done = subprocess.run([sys.executable, "-B", TEST, "-f"], env=env, capture_output=True, text=True, timeout=300)
    return done.returncode, done.stdout + done.stderr


class CouplingExemptionsMutationTest(unittest.TestCase):
    def test_the_test_fails_against_every_mutant(self) -> None:
        survivors = []
        for name, (path, old, new) in MUTANTS.items():
            with tempfile.TemporaryDirectory() as root:
                scripts = scratch_core(root)
                mutate(scripts, path, old, new)
                rc, out = run_test(scripts)
                if mutant_verdict.survived(name, rc, out):
                    survivors.append(name)
        self.assertEqual([], survivors, "mutants coupling_exemptions_test.py does not catch")

    def test_the_test_passes_against_the_unmutated_copy(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            rc, out = run_test(scratch_core(root))
        self.assertEqual(0, rc, out)


if __name__ == "__main__":
    unittest.main()
