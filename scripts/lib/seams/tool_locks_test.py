#!/usr/bin/env python3
"""tool_locks.py: ONE contract suite run against both lock tables -- kernel lock files in a temporary directory and the
in-memory set -- so the in-memory `Locks` a unit test hands a tool behaves as the real one: one holder a name, a name
this holder owns taken again at once and never busy to it, a given-back name free to the next. Beside it, the kernel
table's own boundary: a lock another PROCESS holds is busy, and is free once that process has ended."""
from __future__ import annotations

import os
import select
import subprocess
import sys
import tempfile
import unittest
from typing import Optional

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from seams.tool_locks import GateFiles, InMemoryLockTable, KernelLockFiles, LockTable, Locks, held_now  # noqa: E402


class Contract:
    """Holds the suite out of unittest's discovery: only its subclasses run."""

    class LocksContract(unittest.TestCase):
        """A subclass gives `table()`: a fresh table two holders share."""

        def table(self) -> LockTable:
            raise NotImplementedError

        def setUp(self) -> None:
            shared = self.table()
            self.first, self.second = Locks(shared), Locks(shared)

        def test_one_holder_a_name(self) -> None:
            self.assertTrue(self.first.take("27150"))
            self.assertFalse(self.second.take("27150"))
            self.assertTrue(self.second.take("27151"))

        def test_a_name_held_is_taken_again_by_its_holder_and_busy_only_to_the_other(self) -> None:
            self.assertFalse(self.second.busy("27150"))
            self.assertTrue(self.first.take("27150"))
            self.assertTrue(self.first.take("27150"))
            self.assertFalse(self.first.busy("27150"))
            self.assertTrue(self.second.busy("27150"))

        def test_a_name_given_back_is_free_to_the_next_holder(self) -> None:
            self.assertTrue(self.first.take("27150"))
            self.first.give("27150")
            self.first.give("27150")  # giving back what is not held is nothing
            self.assertFalse(self.second.busy("27150"))
            self.assertTrue(self.second.take("27150"))


class InMemoryLocksTest(Contract.LocksContract):
    def table(self) -> LockTable:
        return InMemoryLockTable()


class KernelLocksTest(Contract.LocksContract):
    def table(self) -> LockTable:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        return KernelLockFiles(os.path.join(directory.name, "made-by-the-first-hold"), os.getpid())

    def test_a_lock_another_process_holds_is_busy_until_that_process_ends(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        holder = ("import sys; sys.path.insert(0, sys.argv[1]); from seams.tool_locks import KernelLockFiles, Locks; "
                  "locks = Locks(KernelLockFiles.at(sys.argv[2])); print(locks.take('27150'), flush=True); sys.stdin.read()")
        library = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        child = subprocess.Popen([sys.executable, "-c", holder, library, directory.name], stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, text=True)
        self.addCleanup(child.kill)
        assert child.stdout is not None and child.stdin is not None
        self.assertEqual("True", child.stdout.readline().strip())
        here = Locks(KernelLockFiles.at(directory.name))
        self.assertTrue(here.busy("27150"))
        self.assertFalse(here.take("27150"))
        child.stdin.close()
        self.assertEqual(0, child.wait(timeout=30))
        child.stdout.close()
        self.assertFalse(here.busy("27150"))
        self.assertTrue(here.take("27150"))

    def test_a_waiting_taker_gets_the_lock_once_its_holder_lets_go(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        path = os.path.join(directory.name, "waited")
        library = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        script = ("import sys, time; sys.path.insert(0, sys.argv[1]); from seams.tool_locks import FileLock; lock = FileLock(sys.argv[2]); "
                  "print(lock.take(1, wait=sys.argv[3] == 'wait'), flush=True); sys.stdin.read()")
        holder = subprocess.Popen([sys.executable, "-c", script, library, path, "no"], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE, text=True)
        self.addCleanup(holder.kill)
        assert holder.stdout is not None and holder.stdin is not None
        self.assertEqual("True", holder.stdout.readline().strip())
        waiter = subprocess.Popen([sys.executable, "-c", script, library, path, "wait"], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE, text=True)
        self.addCleanup(waiter.kill)
        assert waiter.stdout is not None and waiter.stdin is not None
        self.assertIsNone(self.first_line_within(waiter, 1.0), "the waiter is still waiting")
        holder.stdin.close()
        holder.wait(timeout=30)
        self.assertEqual("True", waiter.stdout.readline().strip())
        waiter.stdin.close()
        waiter.wait(timeout=30)

    def test_held_now_says_whether_the_block_holds_the_lock_and_gives_it_back_after(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        path = os.path.join(directory.name, "slot-0.lock")
        with held_now(path) as first:
            with held_now(path) as second:  # another open file description of the same file: refused, never waited for
                self.assertEqual((True, False), (first, second))
        with held_now(path) as again:
            self.assertTrue(again)
        self.assertEqual("", open(path).read(), "the probe writes nothing")

    def test_the_gate_files_hand_out_slots_in_order_then_none_and_tickets_on_the_descriptor_asked(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        files = GateFiles()
        slots = os.path.join(directory.name, "slots")
        first = files.first_free(slots, 2, 201, 4242)
        second = files.first_free(slots, 2, 202, 4242)
        self.assertEqual(
            ([os.path.join(slots, "1.flock"), os.path.join(slots, "2.flock")], None),
            ([lock.path for lock in (first, second) if lock], files.first_free(slots, 2, 203, 4242)))
        for lock in (first, second):
            assert lock is not None
            lock.give()
        ticket = files.ticket_on(os.path.join(directory.name, "tickets"), 7, 204)
        self.addCleanup(ticket.close)
        self.assertEqual((204, True), (ticket.fd, os.path.basename(ticket.path).startswith("t-7-")))

    @staticmethod
    def first_line_within(child: "subprocess.Popen[str]", seconds: float) -> Optional[str]:
        """Whether `child` has said a line within `seconds` (None when not), by a select on its output."""
        assert child.stdout is not None
        ready, _, _ = select.select([child.stdout], [], [], seconds)
        return child.stdout.readline() if ready else None


if __name__ == "__main__":
    unittest.main()
