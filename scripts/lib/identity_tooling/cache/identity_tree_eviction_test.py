"""identity_tree_eviction.py: the pure decision (order, budget, in use, halves, grace) and the effects over the in-memory
files and lock table; the shim's black-box over real trees and a real lock is scripts/identity-tools-test.sh."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.cache.identity_tree_eviction import LAST_USED, CachedTree, TreeEviction, budget, to_evict  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402

NOW = 10_000.0


def trees(*names_and_ages: str) -> List[CachedTree]:
    """`name:age` pairs: used `age` seconds before NOW."""
    return [CachedTree(n, NOW - float(a)) for n, a in (x.split(":") for x in names_and_ages)]


class DecisionTest(unittest.TestCase):
    def decide(self, cached: List[CachedTree], keep: int = 2, in_use: frozenset[str] = frozenset(),
               built: str = "new", grace: int = 0) -> List[str]:
        return to_evict(cached, in_use, built, keep, NOW, grace)

    def test_within_the_budget_nothing_goes(self) -> None:
        self.assertEqual([], self.decide(trees("a:5", "b:4"), keep=2))

    def test_past_it_the_least_recently_used_go_first_down_to_the_budget(self) -> None:
        self.assertEqual(["a", "b"], self.decide(trees("c:1", "a:30", "b:20", "d:2"), keep=2))

    def test_a_tree_in_use_stays_though_the_oldest(self) -> None:
        self.assertEqual(["b"], self.decide(trees("a:30", "b:20", "c:1"), keep=2, in_use=frozenset({"a"})))

    def test_the_tree_just_built_stays_though_the_oldest(self) -> None:
        self.assertEqual(["a"], self.decide(trees("new:99", "a:30", "c:1"), keep=2))

    def test_a_half_is_never_removed_nor_counted(self) -> None:
        cached = trees("x.part:99", "x.evicting.part:99", "y.tar-7:99", "a:5", "b:4")
        self.assertEqual([], self.decide(cached, keep=2))

    def test_a_tree_used_within_the_grace_stays(self) -> None:
        self.assertEqual(["a"], self.decide(trees("a:5000", "b:100", "c:50"), keep=2, grace=3600))

    def test_when_every_excess_tree_is_protected_fewer_go_than_the_budget_asks(self) -> None:
        self.assertEqual([], self.decide(trees("a:30", "b:20", "c:1"), keep=1, in_use=frozenset({"a", "b", "c"})))


class BudgetTest(unittest.TestCase):
    def test_the_defaults_and_the_environments_override(self) -> None:
        self.assertEqual((24, 3600), budget({}))
        self.assertEqual((3, 0), budget({"KINOWO_IDENTITY_TREE_KEEP": "3", "KINOWO_IDENTITY_TREE_GRACE_SECONDS": "0"}))


class EffectsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.clock = ManualClock()
        self.files = Files.in_memory("/cache", now=self.clock.wall)
        self.table = InMemoryLockTable()
        self.make = lambda keep=2, grace=0: TreeEviction(self.files, Locks(self.table), "/cache/refs", keep, grace, self.clock)

    def tree(self, name: str, age: float) -> None:
        self.clock.advance(1)
        self.files.write_text(f"/cache/refs/{name}/{LAST_USED}", "")

    def names(self) -> List[str]:
        return self.files.list("/cache/refs")

    def test_the_oldest_unused_trees_are_removed_whole_and_the_one_built_kept(self) -> None:
        for name in ("a", "b", "c", "new"):
            self.tree(name, 0)
        removed = self.make().evict("new")
        self.assertEqual((["a", "b"], ["c", "new"]), (removed, self.names()))

    def test_a_tree_another_process_uses_is_kept_and_its_lock_goes_with_an_evicted_one(self) -> None:
        for name in ("a", "b", "c", "new"):
            self.tree(name, 0)
        other = Locks(self.table)
        self.assertTrue(other.take("use-a-4242"))
        self.files.write_text("/cache/locks/use-a-4242.flock", "")  # the kernel table's file, which the in-memory one has no listing of
        self.files.write_text("/cache/locks/use-b-7.flock", "")
        removed = self.make().evict("new")
        self.assertEqual((["b", "c"], ["a", "new"]), (removed, self.names()))
        self.assertFalse(self.files.exists("/cache/locks/use-b-7.flock"))

    def test_a_tree_this_process_used_is_kept(self) -> None:
        for name in ("a", "b", "new"):
            self.tree(name, 0)
        eviction = self.make(keep=1)
        eviction.use("a")
        self.assertEqual(["b"], eviction.evict("new"))

    def test_a_tree_from_before_the_marker_counts_as_the_oldest(self) -> None:
        self.files.write_text("/cache/refs/old/build.sbt", "x")
        self.tree("b", 0)
        self.tree("new", 0)
        self.assertEqual(["old"], self.make().evict("new"))


if __name__ == "__main__":
    unittest.main()
