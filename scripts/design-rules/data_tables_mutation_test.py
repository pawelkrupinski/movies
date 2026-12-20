#!/usr/bin/env python3
"""THE DATA TABLES' CHECK FAILS CLOSED, proved by mutation (design_check_mutation_test.py's model): each mutant below is
scripts/design-rules/ with ONE check of data_tables.py, or of the exception model it asks (exemptions.py), taken out, and
data_tables_test.py must FAIL against every one. A mutant is applied by exact text; a mutant whose text is not in its file
exactly once fails this test too (re-aim it). The mutated copy runs beside links to the real scripts/lib and scripts/ci."""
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
TEST = os.path.join(HERE, "data_tables_test.py")
# name -> (file, exact text in it, what replaces it)
MUTANTS: Dict[str, Tuple[str, str, str]] = {
    "a table holding logic passes": ("data_tables.py", "        if key in data:\n            continue", "        if True:\n            continue"),
    "a malformed row is skipped": ("table_cli.py", "if len(cols) != columns or not well_formed(cols):", "if False:"),
    "a key declared twice passes": ("table_cli.py", "elif (cols[0], cols[1]) in seen:", "elif False:"),
    "the tables never fail": ("table_cli.py", "        if found:\n            print(title)", "        if False:\n            print(title)"),
    "the exception model is not asked": ("data_tables.py", "    found += exemptions.refusals(TABLE, text, {(KIND, key): 1.0 for key in declared}, ranges)", "    pass"),
    "a row's why is not linted": ("exemptions.py", 'out += [f"{kind} {key}: {p}" for p in reason(key, why)]', "pass"),
    "a row needs no date": ("exemptions.py", "if not coupling_reasons.ISO_DATE.match(added):", "if False:"),
    "a row of another kind passes": ("exemptions.py", "for kind, key in sorted(rows) if kind not in table.kinds]", "for kind, key in sorted(rows) if False]"),
    "a row added needs no trailer": ("exemptions.py", 'out += [f"{u} (no `{trailer}:` trailer)"', 'out += [] and [f"{u} (no `{trailer}:` trailer)"'),
    "a why needs no lead": ("exemptions.py", 'if not text.partition(":")[1] or not text.partition(":")[0].strip():', "if False:"),
    "a short why passes": ("exemptions.py", "if len(rest.strip()) < coupling_reasons.REASON_MIN_CHARS or len(rest.split()) < coupling_reasons.REASON_MIN_WORDS:", "if False:"),
    "a generic why passes": ("exemptions.py", "for rx, phrase in coupling_reasons.GENERIC_REASONS if re.search(rx, lowered)]", "for rx, phrase in () if re.search(rx, lowered)]"),
}


def scratch_core(root: str) -> str:
    """A copy of scripts/design-rules (the mutable one) beside links to scripts/lib, scripts/ci, scripts/ratchets_lib and vendor/."""
    scripts = os.path.join(root, "scripts")
    os.makedirs(scripts)
    shutil.copytree(HERE, os.path.join(scripts, "design-rules"), ignore=shutil.ignore_patterns("__pycache__"))
    for name in ("lib", "ci", "ratchets_lib"):
        os.symlink(os.path.join(SCRIPTS, name), os.path.join(scripts, name))
    os.symlink(os.path.join(os.path.dirname(SCRIPTS), "vendor"), os.path.join(root, "vendor"))  # the library ratchets_lib enables
    return os.path.join(scripts, "design-rules")


def mutate(core: str, path: str, old: str, new: str) -> None:
    full = os.path.join(core, path)
    with open(full, encoding="utf-8") as f:
        text = f.read()
    if text.count(old) != 1:
        raise AssertionError(f"mutant text not in {path} exactly once: {old!r}")
    with open(full, "w", encoding="utf-8") as f:
        f.write(text.replace(old, new))


def run_test(core: str) -> Tuple[int, str]:
    env = {**os.environ, "DATA_TABLES_UNDER_TEST": os.path.join(core, "data_tables.py")}
    done = subprocess.run([sys.executable, "-B", TEST, "-f"], env=env, capture_output=True, text=True, timeout=300)
    return done.returncode, done.stdout + done.stderr


class DataTablesMutationTest(unittest.TestCase):
    def test_the_test_fails_against_every_mutant(self) -> None:
        survivors = []
        for name, (path, old, new) in MUTANTS.items():
            with tempfile.TemporaryDirectory() as root:
                core = scratch_core(root)
                mutate(core, path, old, new)
                rc, out = run_test(core)
                if mutant_verdict.survived(name, rc, out):
                    survivors.append(name)
        self.assertEqual([], survivors, "mutants data_tables_test.py does not catch")

    def test_the_test_passes_against_the_unmutated_copy(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            rc, out = run_test(scratch_core(root))
        self.assertEqual(0, rc, out)


if __name__ == "__main__":
    unittest.main()
