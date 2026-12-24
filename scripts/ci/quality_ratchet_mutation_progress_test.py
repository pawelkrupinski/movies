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
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "quality-ratchet-mutation-test.sh")
SUITE = '''import os, unittest
scratch = os.environ["PROGRESS_DIR"]
clean = not os.environ.get("QUALITY_RATCHET_UNDER_TEST")
def hold(name):  # a FIFO: blocks until the test opens it for writing
    open(scratch + "/" + name).read()
class Quiet(unittest.TestCase):
    def test_a_mutant_fails_it(self):
        if not clean:
            self.fail("the mutant is caught")
    def test_b_hold_for_the_sample(self):
        if clean:
            open(scratch + "/started", "w").close()
            hold("go")
    def test_c_one(self): pass
    def test_d_two(self): pass
    def test_e_held_until_released(self):
        if clean:  # the script prints nothing of its own until the suite ends: what grew by now grew meanwhile
            hold("release")
unittest.main()
'''


class MutationProgressTest(unittest.TestCase):
    def test_the_clean_run_writes_output_while_it_runs(self) -> None:
        with tempfile.TemporaryDirectory() as scratch:
            suite, out = os.path.join(scratch, "suite.py"), os.path.join(scratch, "out")
            with open(suite, "w") as f:
                f.write(SUITE)
            for name in ("go", "release"):
                os.mkfifo(os.path.join(scratch, name))
            env = dict(os.environ, QUALITY_RATCHET_SUITE=suite, PROGRESS_DIR=scratch, KINOWO_GOVERNOR="0")
            with open(out, "w") as sink:
                proc = subprocess.Popen(["bash", SCRIPT], stdout=sink, stderr=subprocess.STDOUT, env=env)
            grew = False
            try:
                self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(scratch + "/started")), "the clean run never started")
                before = os.path.getsize(out)
                release(scratch, "go")
                grew = cli_harness.wait_until(lambda: os.path.getsize(out) > before, 20)
            finally:
                release(scratch, "release")  # lets the suite end, whatever the verdict
                proc.wait(timeout=120)
            self.assertTrue(grew, "the clean run wrote nothing while it ran: a stall watchdog sees a hung test")


def release(scratch: str, name: str, bound: float = 20) -> None:
    """Writes into the FIFO once its reader has it open (a write-open without a reader fails at once, ENXIO), so the cleanup
    of a run whose suite never got that far gives up after `bound` seconds instead of hanging."""
    opened: list[int] = []

    def open_for_writing() -> bool:
        try:
            opened.append(os.open(os.path.join(scratch, name), os.O_WRONLY | os.O_NONBLOCK))
        except OSError:
            return False
        return True

    if cli_harness.wait_until(open_for_writing, bound):
        with os.fdopen(opened[0], "w") as fifo:
            fifo.write("go\n")


if __name__ == "__main__":
    unittest.main()
