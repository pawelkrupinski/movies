#!/usr/bin/env python3
"""THE ONE SLEEP RULE's tests (sleep_rule.py): a sleep with its row passes; one with no row (any tree), past its row or
below it is refused; a row's date and why are linted; a row added in the pushed range needs `Design:`."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import tempfile
import unittest
from typing import Callable, Dict, Generator, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
from harness import cli_harness  # noqa: E402
import sleep_rule as rule  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ADAPTER = ("sleep-use\tbase/Sleep.scala\t2026-12-02\tthe sleep adapter: the process's one blocking sleep, which the"
           " composition roots hand down\t1\n")


@contextlib.contextmanager
def checkout(rows: str) -> Generator[str]:
    """A scratch git checkout, its base commit holding no rows, `rows` written (uncommitted) as the table."""
    old = os.getcwd()
    with tempfile.TemporaryDirectory() as root:
        os.chdir(root)
        try:
            cli_harness.scratch_repo(root)
            os.makedirs("test/resources")
            with open("README", "w") as f:
                f.write("base\n")
            cli_harness.commit_all(root, "base")
            with open(rule.TABLE, "w") as f:
                f.write(rows)
            yield root
        finally:
            os.chdir(old)


def uses(counts: Dict[str, int]) -> rule.Measured:
    return {(rule.KIND, path): float(n) for path, n in counts.items()}


def run(call: Callable[[], bool]) -> Tuple[bool, str]:
    out = io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
        return call(), out.getvalue()


class SleepRuleTest(unittest.TestCase):
    def test_a_sleep_with_its_row_passes(self) -> None:
        with checkout(ADAPTER):
            ok, said = run(lambda: rule.check(Files.here(), uses({"base/Sleep.scala": 1}), []))
        self.assertTrue(ok, said)

    def test_a_new_sleep_with_no_row_is_refused_in_any_tree(self) -> None:
        with checkout(ADAPTER):
            ok, said = run(lambda: rule.check(Files.here(), uses({"base/Sleep.scala": 1, "x/src/test/scala/S.scala": 1}), []))
        self.assertFalse(ok)
        self.assertIn("x/src/test/scala/S.scala: 1 use(s) with no row", said)

    def test_a_sleep_past_its_row_is_refused_and_a_fall_must_lower_or_strike_it(self) -> None:
        for counts, expected in (({"base/Sleep.scala": 2}, "past its exemption's limit"), ({}, "strike its exemption")):
            with checkout(ADAPTER):
                ok, said = run(lambda: rule.check(Files.here(), uses(counts), []))
            self.assertFalse(ok)
            self.assertIn(expected, said)

    def test_a_row_with_a_generic_why_or_no_date_is_refused(self) -> None:
        with checkout("sleep-use\tbase/Sleep.scala\tyesterday\tsleep: it is needed\t1\n"):
            ok, said = run(lambda: rule.check(Files.here(), uses({"base/Sleep.scala": 1}), []))
        self.assertFalse(ok)
        self.assertIn("no YYYY-MM-DD date", said)
        self.assertIn("`needed` is generic", said)

    def test_a_row_added_in_the_range_needs_a_design_trailer(self) -> None:
        for trailer, expected in (("", False), ("\nDesign: the adapter is the one sleep the roots hand down", True)):
            with checkout(ADAPTER) as root:
                cli_harness.commit_all(root, "sleep\n\nwhy" + ("\n" if trailer else "") + trailer + "\nCo-Authored-By: x <x@x>")
                ok, said = run(lambda: rule.check(Files.here(), uses({"base/Sleep.scala": 1}), ["HEAD~1..HEAD"]))
            self.assertEqual(expected, ok, said)

    def test_a_concurrency_exception_row_is_linted_and_added_only_under_a_design_trailer(self) -> None:
        """THE CONCURRENCY EXCEPTIONS (2026-12-16): a kept lock's row carries a date and a specific why, and lands only with
        `Design:` (its limit is the nosync ratchet's to hold)."""
        specific = ("lock-use\ta/L.scala\t2026-12-16\ttwo-field invariant: the reader swaps the pair and its version together,"
                    " which no single atomic reference over the store expresses\t1\n")
        for row, trailer, expected in ((specific, "\nDesign: the two-field invariant", True), (specific, "", False),
                                       ("lock-use\ta/L.scala\t2026-12-16\tneeded for now\t1\n", "\nDesign: kept", False)):
            with checkout(ADAPTER) as root:
                with open(rule.CONCURRENCY_TABLE, "w") as f:
                    f.write(row)
                cli_harness.commit_all(root, "lock\n\nwhy" + ("\n" if trailer else "") + trailer + "\nCo-Authored-By: x <x@x>")
                ok, said = run(lambda: rule.check(Files.here(), uses({"base/Sleep.scala": 1}), ["HEAD~1..HEAD"]))
            self.assertEqual(expected, ok, said)
            if not expected:
                self.assertRegex(said, "lock-use a/L.scala: `needed` is generic|concurrency-exceptions.tsv carries `Design:`")

    def test_the_measure_counts_a_sleep_in_every_tree(self) -> None:
        self.assertEqual({("sleep-use", "a/src/test/A.scala"): 2.0, ("sleep-use", "a/src/main/B.scala"): 1.0},
                         rule.measured({"a/src/test/A.scala": "Thread.sleep(1)\nval s: Long => Unit = Thread.sleep",
                                        "a/src/main/B.scala": "TimeUnit.SECONDS.sleep(1)", "a/src/main/C.scala": "sleep(1)"}))


if __name__ == "__main__":
    unittest.main()
