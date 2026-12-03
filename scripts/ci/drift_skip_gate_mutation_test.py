#!/usr/bin/env python3
"""THE DRIFT SKIP GATE FAILS CLOSED, proved by mutation (as takes_skip_gate_mutation_test.py proves the takes skip gate's):
each mutant below is drift_skip_gate.py with ONE check taken out, and drift_skip_gate_test.py must FAIL against every one
-- a check whose removal no test notices could silently stop working and leave out a drift row that should run. Each
mutant is applied by exact text; a mutant whose text is not in the gate exactly once fails this test too (the gate
changed: re-aim the mutant at the new check). The gate test loads the mutant from its own path
(DRIFT_SKIP_GATE_UNDER_TEST), its imports resolved from the checkout's scripts/ci and scripts/lib."""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from typing import Dict, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from seams.tool_files import Files  # noqa: E402

GATE = os.path.join(HERE, "drift_skip_gate.py")
TEST = os.path.join(HERE, "drift_skip_gate_test.py")
# name -> (exact text in the gate, what replaces it)
MUTANTS: Dict[str, Tuple[str, str]] = {
    "the mode is not checked": ('require(mode in ("shadow", "enforce"),', "require(True,"),
    "commit names are not checked": ("require(bool(FULL_NAME.match(since) and FULL_NAME.match(head)),", "require(True,"),
    "one commit is allowed": ("require(since != head,", "require(True,"),
    "unpinned pairs are allowed": ("require(bool(pairs_hash(pairs)),", "require(True,"),
    "moved pairs are allowed": ("require(pairs_hash(pairs) == since_pairs,", "require(True,"),
    "a failed diff reads as no change": ("require(changed is not None,", "require(True,"),
    "changed tooling is allowed": ("require(not tooling,", "require(True,"),
    "no path reaches a country": ("if replay_input(path) and not NOT_BUILT.match(path):", "if False:"),
    "an input reaching no country skips": ("out |= reach(path) or set(CODES)", "out |= reach(path)"),
    "another run's status is trusted": ("int(found.group(2)) == run_id", "True"),
    "a failed footprint skips": ('return Decision([], f"RUN every country: the footprint failed',
                                 'return Decision(list(CODES), f"RUN every country: the footprint failed'),
    "a red previous run is skipped from": ('(run, pairs) if run.get("conclusion") == "success" else', "(run, pairs) if True else"),
    "a running previous run is walked past": ('if run.get("status") != "completed":', "if False:"),
    "a failed row agrees": ('agree = all(c == "success" for c in rows.values())', "agree = True"),
    "an undecided row counts as a skip": ('if not rows or any(c not in ("success", "failure") for c in rows.values()):',
                                          "if not rows:"),
}


def run_test(gate: str) -> Tuple[int, str]:
    env = {**os.environ, "DRIFT_SKIP_GATE_UNDER_TEST": gate}
    done = subprocess.run([sys.executable, TEST, "-f"], env=env, capture_output=True, text=True, timeout=300)
    return done.returncode, done.stdout + done.stderr


class DriftSkipGateMutationTest(unittest.TestCase):
    def test_the_gate_test_fails_against_every_mutant_and_passes_against_the_gate(self) -> None:
        files = Files.here()
        source = files.read_text(GATE)
        with files.scratch("drift-skip-mutants-") as work:
            for i, (name, (frm, to)) in enumerate(MUTANTS.items()):
                with self.subTest(mutant=name):
                    self.assertEqual(1, source.count(frm), f"the mutant '{name}' is not aimed at exactly one check")
                    path = f"{work}/mutant-{i}.py"
                    files.write_text(path, source.replace(frm, to, 1))
                    code, output = run_test(path)
                    self.assertNotEqual(0, code, f"drift_skip_gate_test.py passed against the mutant '{name}':\n{output}")
        code, output = run_test(GATE)
        self.assertEqual(0, code, f"drift_skip_gate_test.py fails against the gate itself:\n{output}")


if __name__ == "__main__":
    unittest.main()
