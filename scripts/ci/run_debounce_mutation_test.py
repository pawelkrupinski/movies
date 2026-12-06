#!/usr/bin/env python3
"""THE DEBOUNCE FAILS CLOSED, proved by mutation: each mutant is run_debounce.py with ONE guard taken out (or loosened),
and run_debounce_test.py must FAIL against every one -- a guard whose removal no test notices could silently stop
working and let a run leave out rows it owes a verdict (a red debounced, a stale window, an unread run read as covered).
Each mutant is applied by exact text; one whose text is not in the module exactly once fails here too (the module
changed: re-aim it). The module is pure, so each mutant is loaded in-process and the rule's tests run against it.
Run: python3 scripts/ci/run_debounce_mutation_test.py"""
from __future__ import annotations

import os
import sys
import types
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE]
import run_debounce_test as spec  # noqa: E402

SOURCE = os.path.join(HERE, "run_debounce.py")
# name -> (exact text in the module, what replaces it)
MUTANTS: dict[str, tuple[str, str]] = {
    "an unread job list reads as left out": ("    if jobs is None:\n        return Coverage.UNREAD",
                                             "    if jobs is None:\n        return Coverage.LEFT_OUT"),
    "a skipped measured job counts as ran": (" and job.get(\"conclusion\") in DECIDED for job in jobs)", " for job in jobs)"),
    "later runs count as before": ("int(r.get(\"databaseId\") or 0) < run_id", "int(r.get(\"databaseId\") or 0) < sys.maxsize"),
    "the walk is unbounded": ("    for run in decided[:WALK]:", "    for run in decided:"),
    "an unread run is skipped over": ("        if seen is Coverage.UNREAD:", "        if False:"),
    "a red measured run is debounced": ("    if measured.get(\"conclusion\") != \"success\":", "    if False:"),
    "the window never closes": ("    if age < rule.minutes:\n        return Answer(True,", "    if True:\n        return Answer(True,"),
    "the tail ignores a busy lane": ("    if busy:", "    if False:"),
    "the tail covers a red newest run": ("    if newest.get(\"conclusion\") != \"success\":", "    if False:"),
    "the tail re-runs a covered main": ("    if measured is newest:", "    if False:"),
    "the tail dispatches past an unread run": ("Answer(not why.startswith(\"run \"),", "Answer(True,"),
    "the tail ignores the window": ("    if age < rule.minutes:\n        return Answer(False, f\"not yet",
                                    "    if False:\n        return Answer(False, f\"not yet"),
}


def load(text: str) -> types.ModuleType:
    mutant = types.ModuleType("run_debounce_mutant")
    mutant.__file__ = SOURCE
    # registered while it loads: a dataclass with string annotations looks its module up there (Python 3.14 does)
    sys.modules[mutant.__name__] = mutant
    try:
        exec(compile(text, SOURCE, "exec"), mutant.__dict__)
    finally:
        del sys.modules[mutant.__name__]
    mutant.Coverage = spec.run_debounce.Coverage  # one enum: the tests compare by identity
    return mutant


def failures(module: types.ModuleType) -> int:
    """The rule's tests' failures and errors with `module` under test."""
    spec.module = module
    try:
        suite = unittest.defaultTestLoader.loadTestsFromModule(spec)
        with open(os.devnull, "w") as quiet:
            result = unittest.TextTestRunner(stream=quiet, verbosity=0).run(suite)
        return len(result.failures) + len(result.errors)
    finally:
        spec.module = spec.run_debounce


class DebounceMutationTest(unittest.TestCase):
    def test_the_rule_tests_pass_on_the_module_and_fail_on_every_mutant(self) -> None:
        with open(SOURCE) as f:
            source = f.read()
        self.assertEqual(0, failures(load(source)), "the unmutated module fails its own test")
        for name, (frm, to) in MUTANTS.items():
            with self.subTest(mutant=name):
                self.assertEqual(1, source.count(frm), f"the mutant '{name}' is not aimed at exactly one guard")
                self.assertGreater(failures(load(source.replace(frm, to))), 0, f"no test notices: {name}")


if __name__ == "__main__":
    unittest.main()
