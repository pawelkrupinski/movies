"""quality-ratchet-mutation-test.sh writes output while the suite runs against the tool itself (the clean run).

That run is one process waiting on short git children: a minute or more with next to no CPU of its own under load, and
run-script-tests' stall watchdog (scripts/stall_watch.py: CPU, a runnable process or a written log) ended the test STALLED
on 2026-12-24 (laptop load 45; reproduced with --stall 20). Output written meanwhile is the progress the watchdog sees.
A slow stand-in suite replaces quality_ratchet_test.py (QUALITY_RATCHET_SUITE): against a mutant it fails at once, clean
it passes after a few quiet seconds, leaving a marker when it is done.
Run: python3 scripts/ci/quality_ratchet_mutation_progress_test.py"""
from __future__ import annotations

import os
import subprocess
import tempfile
import time
import unittest

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "quality-ratchet-mutation-test.sh")
SUITE = '''import os, sys, time, unittest
marker = os.environ["PROGRESS_DIR"]
class Slow(unittest.TestCase):
    def test_a_mutant_fails_it_and_the_clean_tool_passes_it(self):
        if os.environ.get("QUALITY_RATCHET_UNDER_TEST"):
            self.fail("the mutant is caught")
    def test_each_one_takes_a_second(self):
        if not os.environ.get("QUALITY_RATCHET_UNDER_TEST"):
            open(marker + "/started", "w").close()
    def test_one(self): time.sleep(1.5)
    def test_two(self): time.sleep(1.5)
    def test_three(self): time.sleep(1.5)
    def test_zz_last(self):
        if not os.environ.get("QUALITY_RATCHET_UNDER_TEST"):
            open(marker + "/done", "w").close()
            time.sleep(2)  # the script prints nothing of its own until the suite ends: what grew by now grew meanwhile
unittest.main()
'''


class MutationProgressTest(unittest.TestCase):
    def test_the_clean_run_writes_output_while_it_runs(self) -> None:
        with tempfile.TemporaryDirectory() as scratch:
            suite, out = os.path.join(scratch, "suite.py"), os.path.join(scratch, "out")
            with open(suite, "w") as f:
                f.write(SUITE)
            env = dict(os.environ, QUALITY_RATCHET_SUITE=suite, PROGRESS_DIR=scratch, KINOWO_GOVERNOR="0")
            with open(out, "w") as sink:
                proc = subprocess.Popen(["bash", SCRIPT], stdout=sink, stderr=subprocess.STDOUT, env=env)
            try:
                self.assertTrue(wait_for(lambda: os.path.exists(scratch + "/started")), "the clean run never started")
                before = os.path.getsize(out)
                self.assertTrue(wait_for(lambda: os.path.exists(scratch + "/done")), "the clean run never finished")
                grown = os.path.getsize(out) - before
            finally:
                proc.wait(timeout=120)
            self.assertGreater(grown, 0, "the clean run wrote nothing while it ran: a stall watchdog sees a hung test")


def wait_for(condition, bound: float = 120.0) -> bool:  # type: ignore[no-untyped-def]
    end = time.monotonic() + bound
    while not condition():
        if time.monotonic() > end:
            return False
        time.sleep(0.05)
    return True


if __name__ == "__main__":
    unittest.main()
