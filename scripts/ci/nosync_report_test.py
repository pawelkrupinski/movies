#!/usr/bin/env python3
"""THE NO-synchronized RATCHET's tests (nosync_report.py): a new use or a rising file is refused, a fall must be recorded,
a recorded fall passes, no trailer admits a rise, and an update never records one."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import tempfile
import unittest
from typing import Callable, Dict, Generator, Tuple

sys.path[:0] = [os.path.dirname(os.path.abspath(__file__))]
import baseline_ratchet  # noqa: E402
from harness import cli_harness  # noqa: E402
import nosync_report as report  # noqa: E402


def rows(counts: Dict[str, int]) -> baseline_ratchet.Rows:
    current: baseline_ratchet.Rows = {("limit", "sync-use"): 0, ("limit", "lock-use"): 0, ("limit", "volatile-use"): 0, ("limit", "sleep-use"): 0, ("limit", "thread-new"): 0, ("limit", "thread-local"): 0, ("limit", "unexplained-suppression"): 0}
    current.update({("sync-use", path): float(n) for path, n in counts.items()})
    return current


@contextlib.contextmanager
def checkout(recorded: Dict[str, int]) -> Generator[str]:
    """A scratch git checkout holding a committed baseline of `recorded`."""
    old = os.getcwd()
    with tempfile.TemporaryDirectory() as root:
        os.chdir(root)
        try:
            cli_harness.scratch_repo(root)
            os.makedirs("test/resources")
            with open(report.BASELINE, "w") as f:
                f.write(baseline_ratchet.baseline_text(report.SPEC, rows(recorded)))
            cli_harness.commit_all(root, "base")
            yield root
        finally:
            os.chdir(old)


def run(call: Callable[[], bool]) -> Tuple[bool, str]:
    out = io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
        return call(), out.getvalue()


class NosyncReportTest(unittest.TestCase):
    def test_the_recorded_state_passes(self) -> None:
        with checkout({"a/A.scala": 2}):
            ok, said = run(lambda: report.check(rows({"a/A.scala": 2}), []))
        self.assertTrue(ok, said)

    def test_a_new_use_in_a_new_file_is_refused(self) -> None:
        with checkout({"a/A.scala": 2}):
            ok, said = run(lambda: report.check(rows({"a/A.scala": 2, "a/New.scala": 1}), []))
        self.assertFalse(ok)
        self.assertIn("a/New.scala", said)

    def test_a_file_rising_is_refused(self) -> None:
        with checkout({"a/A.scala": 2}):
            ok, said = run(lambda: report.check(rows({"a/A.scala": 3}), []))
        self.assertFalse(ok)
        self.assertIn("past its baseline", said)

    def test_an_unrecorded_fall_is_refused_and_names_the_command(self) -> None:
        with checkout({"a/A.scala": 2, "a/B.scala": 1}):
            ok, said = run(lambda: report.check(rows({"a/A.scala": 1}), []))
        self.assertFalse(ok)
        self.assertIn("scripts/nosync-report --update", said)

    def test_a_recorded_fall_is_accepted(self) -> None:
        with checkout({"a/A.scala": 2, "a/B.scala": 1}):
            fallen = rows({"a/A.scala": 1})
            self.assertTrue(run(lambda: report.update(fallen))[0])
            ok, said = run(lambda: report.check(fallen, []))
        self.assertTrue(ok, said)

    def test_an_update_never_records_a_rise(self) -> None:
        with checkout({"a/A.scala": 2}):
            ok, _ = run(lambda: report.update(rows({"a/A.scala": 3})))
            with open(report.BASELINE) as f:
                text = f.read()
        self.assertFalse(ok)
        self.assertIn("sync-use\ta/A.scala\t2", text)

    def test_a_baseline_edited_up_in_the_pushed_range_is_refused_whatever_the_trailer(self) -> None:
        with checkout({"a/A.scala": 2}) as root:
            with open(report.BASELINE, "w") as f:
                f.write(baseline_ratchet.baseline_text(report.SPEC, rows({"a/A.scala": 3})))
            cli_harness.commit_all(root, "raise\n\nSynchronized: allowed\n\nCo-Authored-By: x <x@x>")
            ok, said = run(lambda: report.check(rows({"a/A.scala": 3}), ["HEAD~1..HEAD"]))
        self.assertFalse(ok)
        self.assertIn("no trailer admits", said)

    def test_a_lock_rise_in_the_range_needs_a_design_trailer(self) -> None:
        for trailer, expected in (("", False), ("\nDesign: no atomic structure expresses the two-field invariant", True)):
            with checkout({"a/A.scala": 1}) as root:
                lock = baseline_ratchet.baseline_text(report.SPEC, rows({"a/A.scala": 1}) | {("lock-use", "a/A.scala"): 1.0})
                with open(report.BASELINE, "w") as f:
                    f.write(lock)
                message = "lock\n\nwhy" + ("\n" if trailer else "") + trailer + "\nCo-Authored-By: x <x@x>"
                cli_harness.commit_all(root, message)
                current = rows({"a/A.scala": 1}) | {("lock-use", "a/A.scala"): 1.0}
                ok, said = run(lambda: report.check(current, ["HEAD~1..HEAD"]))
            self.assertEqual(expected, ok, said)

    def test_a_thread_local_rise_is_refused_whatever_the_design_trailer(self) -> None:
        with checkout({"a/A.scala": 1}) as root:
            current = rows({"a/A.scala": 1}) | {("thread-local", "a/A.scala"): 1.0}
            with open(report.BASELINE, "w") as f:
                f.write(baseline_ratchet.baseline_text(report.SPEC, current))
            cli_harness.commit_all(root, "tl\n\nwhy\n\nDesign: a per-thread scope\nCo-Authored-By: x <x@x>")
            ok, said = run(lambda: report.check(current, ["HEAD~1..HEAD"]))
        self.assertFalse(ok)
        self.assertIn("no trailer admits", said)

    def test_a_suppression_with_no_why_is_refused_whatever_the_design_trailer(self) -> None:
        with checkout({}) as root:
            current = rows({}) | {("unexplained-suppression", "a/src/main/scala/A.scala"): 1.0}
            with open(report.BASELINE, "w") as f:
                f.write(baseline_ratchet.baseline_text(report.SPEC, current))
            cli_harness.commit_all(root, "silence\n\nwhy\n\nDesign: a hook\nCo-Authored-By: x <x@x>")
            ok, said = run(lambda: report.check(current, ["HEAD~1..HEAD"]))
        self.assertFalse(ok)
        self.assertIn("no trailer admits", said)

    def test_a_new_lock_with_no_row_is_refused(self) -> None:
        with checkout({"a/A.scala": 1}):
            ok, said = run(lambda: report.check(rows({"a/A.scala": 1}) | {("lock-use", "a/L.scala"): 1.0}, []))
        self.assertFalse(ok)
        self.assertIn("lock-use a/L.scala", said)

    def test_the_module_totals_group_by_top_directory(self) -> None:
        self.assertEqual({"worker": 3, "web": 1}, report.totals([("sync-use", "worker/a", 2), ("sync-use", "worker/b", 1), ("sync-use", "web/c", 1)]))


if __name__ == "__main__":
    unittest.main()
