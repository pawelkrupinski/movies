#!/usr/bin/env python3
"""baseline_ratchet.check: a checkout with no baseline file is a clean message and a failed check, never a traceback
(agentctl calls the engine's check directly)."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import scratch_git, scratch_repo  # noqa: E402
sys.path.insert(0, HERE)
import baseline_ratchet  # noqa: E402


def spec(baseline: str) -> baseline_ratchet.Spec:
    return baseline_ratchet.Spec(
        title="DEMO", tool="demo", baseline=baseline, header="# demo", hint="fix it", update_command="demo --update",
        held_rows="rows", trailers={"Complexity": ("cognitive",)}, held=lambda _path: True)


class NoBaselineTest(unittest.TestCase):
    def test_check_without_a_baseline_says_so_and_fails(self) -> None:
        with tempfile.TemporaryDirectory() as work:
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                ok = baseline_ratchet.check(spec(os.path.join(work, "nowhere.tsv")), {("limit", "cognitive"): 10.0}, [])
        self.assertFalse(ok)
        self.assertIn("demo: no baseline", err.getvalue())
        self.assertIn("demo --update", err.getvalue())


class RiseOffsetByALaterFallTest(unittest.TestCase):
    """A commit that raises a row owes its trailer though a later commit of the same push falls the row back (net zero):
    the range's own growth used to gate the per-commit check, so such a rise landed with no trailer."""

    def commit(self, row_value: int, message: str) -> str:
        with open(os.path.join(self.work, "baseline.tsv"), "w") as f:
            f.write(f"limit\tcognitive\t10\ncognitive\ta.py:f\t{row_value}\n")
        scratch_git(self.work, "add", "baseline.tsv")
        scratch_git(self.work, "commit", "-q", "-m", message)
        return scratch_git(self.work, "rev-parse", "HEAD").strip()

    def refused(self, rng: str, final: int) -> tuple:
        baseline = baseline_ratchet.parse(f"limit\tcognitive\t10\ncognitive\ta.py:f\t{final}\n")
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            found = baseline_ratchet.unjustified_growth(spec("baseline.tsv"), rng, baseline, baseline_ratchet.Renames())
        return found, out.getvalue()

    def test_a_rise_the_next_commit_falls_back_is_refused_without_its_trailer(self) -> None:
        with tempfile.TemporaryDirectory() as work:
            self.work = work
            scratch_repo(self.work)
            base = self.commit(12, "base")
            self.commit(15, "raises f\n\nCo-Authored-By: x <x@x>")
            head = self.commit(12, "falls f back")
            cwd = os.getcwd()
            os.chdir(work)
            try:
                found, said = self.refused(f"{base}..{head}", 12)
            finally:
                os.chdir(cwd)
        self.assertTrue(found)
        self.assertIn("raises f", said)


class UpdateRisesTest(unittest.TestCase):
    """`update` records a rise like a fall, but says every rise (row, old, new) and fails: the push would refuse it."""

    def update(self, old: str, current: dict) -> tuple:
        with tempfile.TemporaryDirectory() as work:
            path = os.path.join(work, "baseline.tsv")
            with open(path, "w") as f:
                f.write(old)
            err = io.StringIO()
            with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(err):
                ok = baseline_ratchet.update_saying_rises(spec(path), current)
            with open(path) as f:
                return ok, err.getvalue(), f.read()

    OLD = "limit\tcognitive\t10\ncognitive\ta.py:f\t12\n"

    def test_a_raised_row_is_said_and_update_fails(self) -> None:
        ok, err, written = self.update(self.OLD, {("limit", "cognitive"): 10.0, ("cognitive", "a.py:f"): 14.0})
        self.assertFalse(ok)
        self.assertIn("cognitive a.py:f raised 12 -> 14", err)
        self.assertIn("cognitive\ta.py:f\t14", written)

    def test_a_new_row_past_the_limit_is_a_rise(self) -> None:
        ok, err, _ = self.update(self.OLD, {("limit", "cognitive"): 10.0, ("cognitive", "a.py:f"): 12.0,
                                            ("cognitive", "b.py:g"): 11.0})
        self.assertFalse(ok)
        self.assertIn("cognitive b.py:g raised <=10 -> 11", err)

    def test_a_fall_is_recorded_quietly_and_succeeds(self) -> None:
        ok, err, written = self.update(self.OLD, {("limit", "cognitive"): 10.0, ("cognitive", "a.py:f"): 11.0})
        self.assertTrue(ok)
        self.assertEqual("", err)
        self.assertIn("cognitive\ta.py:f\t11", written)


class UnadmittedKindTest(unittest.TestCase):
    """`Spec.unadmitted`: a kind no trailer admits a rise of, in the pushed range and in `update`, while a trailer still
    admits the spec's other kinds (the shell gate's and nosync's `sync-use` rule, once, in the engine)."""

    def unadmitting(self, baseline: str) -> baseline_ratchet.Spec:
        return baseline_ratchet.Spec(
            title="DEMO", tool="demo", baseline=baseline, header="# demo", hint="fix it", update_command="demo --update",
            held_rows="rows", trailers={"Design": ("sync", "lock")}, unadmitted=("sync",), held=lambda _path: True)

    def baseline(self, sync: int, lock: int) -> str:
        return f"limit\tsync\t0\nlimit\tlock\t0\nsync\ta.py\t{sync}\nlock\ta.py\t{lock}\n"

    def push(self, sync: int, lock: int, trailer: str) -> tuple:
        with tempfile.TemporaryDirectory() as work:
            scratch_repo(work)
            path = os.path.join(work, "baseline.tsv")
            commits = []
            for values, message in (((1, 1), "base"), ((sync, lock), f"raise\n\n{trailer}Co-Authored-By: x <x@x>")):
                with open(path, "w") as f:
                    f.write(self.baseline(*values))
                scratch_git(work, "add", "baseline.tsv")
                scratch_git(work, "commit", "-q", "-m", message)
                commits.append(scratch_git(work, "rev-parse", "HEAD").strip())
            cwd = os.getcwd()
            os.chdir(work)
            try:
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    ok = baseline_ratchet.check(self.unadmitting("baseline.tsv"), baseline_ratchet.parse(self.baseline(sync, lock)),
                                                [f"{commits[0]}..{commits[1]}"])
            finally:
                os.chdir(cwd)
        return ok, out.getvalue()

    def test_the_kinds_are_the_unadmitted_then_the_trailers_each_once(self) -> None:
        self.assertEqual(("sync", "lock"), self.unadmitting("b.tsv").kinds)
        self.assertEqual({"Design": ("lock",)}, self.unadmitting("b.tsv").admitted)

    def test_an_unadmitted_rise_is_refused_whatever_trailer_the_commit_carries(self) -> None:
        ok, said = self.push(2, 1, "Design: a reason that sounds good\n")
        self.assertFalse(ok)
        self.assertIn("no trailer admits a rise", said)
        self.assertIn("sync a.py raised 1 -> 2", said)

    def test_an_admitted_kinds_rise_still_needs_and_takes_its_trailer(self) -> None:
        self.assertFalse(self.push(1, 2, "")[0])
        self.assertTrue(self.push(1, 2, "Design: no atomic structure fits the two-field invariant\n")[0])

    def test_update_records_no_rise_of_an_unadmitted_kind_and_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as work:
            path = os.path.join(work, "baseline.tsv")
            with open(path, "w") as f:
                f.write(self.baseline(1, 1))
            err = io.StringIO()
            with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(err):
                ok = baseline_ratchet.update_saying_rises(
                    self.unadmitting(path), {("limit", "sync"): 0.0, ("limit", "lock"): 0.0, ("sync", "a.py"): 2.0, ("lock", "a.py"): 1.0})
            with open(path) as f:
                written = f.read()
        self.assertFalse(ok)
        self.assertIn("sync a.py raised 1 -> 2", err.getvalue())
        self.assertEqual(self.baseline(1, 1), written)


class NumberTest(unittest.TestCase):
    """`Spec.number` reads the baseline's values: the Scala ratchets' are whole numbers, anything else an error."""
    WHOLE = baseline_ratchet.Spec("T", "t", "t.tsv", "", "", "t update", "rows", {"Design": ("k",)}, lambda _: True,
                                  number=lambda text: float(int(text)))

    def test_the_default_reads_a_fraction(self) -> None:
        self.assertEqual({("k", "a"): 1.5}, baseline_ratchet.Spec("T", "t", "t.tsv", "", "", "u", "rows", {}, lambda _: True).read("k\ta\t1.5\n"))

    def test_a_whole_number_spec_reads_integers_and_refuses_a_fraction(self) -> None:
        self.assertEqual({("k", "a"): 2.0}, self.WHOLE.read("k\ta\t2\n"))
        with self.assertRaises(ValueError):
            self.WHOLE.read("k\ta\t1.5\n")


class RowCompareTest(unittest.TestCase):
    """`past_rows` and `fallen_rows`: the one compare of a kind's rows that every ratchet's violations and falls read."""
    NEVER = staticmethod(lambda *_: False)

    def test_a_row_past_its_baseline_row_or_a_new_key_past_the_limit_is_past(self) -> None:
        base = {"a": 5, "b": 5, "c": 5}
        now = {"a": 6, "b": 5, "c": 4, "d": 12, "e": 3}
        self.assertEqual([("a", 6, 5), ("d", 12, None)], baseline_ratchet.past_rows(base, now, 10, self.NEVER))

    def test_a_credited_new_key_is_a_move_and_past_no_limit(self) -> None:
        self.assertEqual([("e", 12, None)], baseline_ratchet.past_rows({}, {"d": 12, "e": 12}, 10, lambda key, _: key == "d"))

    def test_any_new_is_a_limit_every_new_key_is_past(self) -> None:
        self.assertEqual([("a", 0, None)], baseline_ratchet.past_rows({}, {"a": 0}, baseline_ratchet.ANY_NEW, self.NEVER))

    def test_a_row_below_its_baseline_row_or_gone_has_fallen(self) -> None:
        base = {"a": 5, "b": 5, "c": 5, "d": 0}
        self.assertEqual([("a", 5, 4), ("c", 5, None)], baseline_ratchet.fallen_rows(base, {"a": 4, "b": 5, "e": 9}))


if __name__ == "__main__":
    unittest.main()
