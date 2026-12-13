#!/usr/bin/env python3
"""THE REBASE TRANSFER FAILS CLOSED, proved by mutation: each mutant is identity_stamp_carry_transfer.py with ONE guard
taken out (or loosened), and identity_stamp_carry_transfer_test.py must FAIL against every one -- a guard whose removal
no test notices could silently stop working and let a carry skip a re-resolve the change needs (the owner, 2026-12-04).
Each mutant is applied by exact text; one whose text is not in the module exactly once fails here too (the module
changed: re-aim it). The guards' mutants are loaded in-process (the module is pure) and the test class run against
each. Two more take the guard out where it is CALLED -- by `auto` (agentctl land's) and by the pre-push `verify` -- and
run identity_stamp_carry_test.py's test of each, in a sandbox of the tool's import closure (sandbox_closure.py)."""
from __future__ import annotations

import os
import subprocess
import sys
import types
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_stamp_carry_transfer_test as spec  # noqa: E402
from harness import sandbox_closure  # noqa: E402
from seams.tool_files import Files  # noqa: E402

SOURCE = os.path.join(HERE, "identity_stamp_carry_transfer.py")
# name -> (exact text in the module, what replaces it)
MUTANTS: dict[str, tuple[str, str]] = {
    "guard 1 removed: any patch carries": ("    why = patch_refusals(old_patch, new_patch)\n", "    why = []\n"),
    "guard 1 loosened: a differing patch carries": ("    if old_patch != new_patch:", "    if False:"),
    "guard 1 loosened: a missing patch-id carries": ("    if not old_patch or not new_patch:", "    if False:"),
    "guard 2 removed: any base carries": ('    why += digest_refusals("base", old_base, new_base)\n', ""),
    "guard 2 loosened: only the carried stamps compared": ("    for stamp in STAMPS:", "    for stamp in STAMPS[:1] + STAMPS[2:]:"),
    "guard 2 loosened: differing digests carry": ("        elif was != now:", "        elif False:"),
    "guard 2 loosened: an unreadable digest carries": (
        "        if not DIGEST.fullmatch(was) or not DIGEST.fullmatch(now):", "        if False:"),
    "the heads not compared": ('        why += digest_refusals("head", old_head, new_head)\n', "        pass\n"),
}

ROOT = os.path.dirname(HERE)
SPEC = "scripts/identity_stamp_carry_test.py"
# name -> (the file, the exact text where it calls the transfer, what replaces it, the test that must then fail)
WIRING: dict[str, tuple[str, str, str, str]] = {
    "auto never asks": ("scripts/identity_stamp_carry_rows.py", "    if carried and found != (base, head):",
                        "    if False:", "test_auto_never_carries_a_rebase_over_a_main_that_moved_any_stamps_input"),
    "verify never asks": ("scripts/identity_stamp_carry_verify.py",
                          "proof_refusals(ctx, r, base, head, new, proofs) or transfer_refusals_at(ctx, r, base, head, new, stamps)",
                          "proof_refusals(ctx, r, base, head, new, proofs)",
                          "test_a_what_if_carry_the_queue_rebases_over_a_main_that_moved_any_stamps_input_is_refused"),
}


def load(text: str) -> types.ModuleType:
    mutant = types.ModuleType("identity_stamp_carry_transfer_mutant")
    exec(compile(text, SOURCE, "exec"), mutant.__dict__)
    return mutant


def failures(module: types.ModuleType) -> int:
    """The transfer test's failures and errors with `module` under test."""
    spec.module = module
    try:
        suite = unittest.defaultTestLoader.loadTestsFromTestCase(spec.TransferTest)
        with open(os.devnull, "w") as quiet:
            result = unittest.TextTestRunner(stream=quiet, verbosity=0).run(suite)
        return len(result.failures) + len(result.errors)
    finally:
        spec.module = spec.identity_stamp_carry_transfer


def run_spec(sandbox: str, test: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run([sys.executable, f"{sandbox}/{SPEC}", f"StampCarryTest.{test}"], capture_output=True, text=True,
                          timeout=300)


class TransferMutationTest(unittest.TestCase):
    def test_the_transfer_test_passes_on_the_module_and_fails_on_every_mutant(self):
        with open(SOURCE) as f:
            source = f.read()
        self.assertEqual(0, failures(load(source)), "the unmutated module fails its own test")
        for name, (frm, to) in MUTANTS.items():
            with self.subTest(mutant=name):
                self.assertEqual(1, source.count(frm), f"the mutant '{name}' is not aimed at exactly one guard")
                self.assertGreater(failures(load(source.replace(frm, to, 1))), 0, f"no test notices: {name}")

    def test_the_tools_tests_fail_when_auto_or_verify_never_asks_the_transfer(self):
        files = Files.here()
        with files.scratch("stamp-carry-wiring-") as work:
            for i, (name, (path, frm, to, test)) in enumerate(WIRING.items()):
                with self.subTest(mutant=name):
                    source = files.read_text(f"{ROOT}/{path}")
                    self.assertEqual(1, source.count(frm), f"the mutant '{name}' is not aimed at exactly one call")
                    sandbox = f"{work}/mutant-{i}"
                    sandbox_closure.copy(files, ROOT, sandbox, [SPEC, "scripts/identity_stamp_carry.py",
                                                                "scripts/pure_move_check_test.py"])
                    files.copy_script(f"{ROOT}/.gitattributes", f"{sandbox}/.gitattributes")
                    done = run_spec(sandbox, test)  # the sandbox's unmutated tool passes it: the mutant's failure is its own
                    self.assertEqual(0, done.returncode, f"the sandbox fails unmutated: {done.stdout}{done.stderr}")
                    files.replace_text(f"{sandbox}/{path}", source.replace(frm, to, 1))
                    done = run_spec(sandbox, test)
                    self.assertNotEqual(0, done.returncode, f"no test notices: {name}\n{done.stdout}{done.stderr}")


if __name__ == "__main__":
    unittest.main()
