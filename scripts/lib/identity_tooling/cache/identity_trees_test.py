"""identity_trees.py: a seed read while another process evicts it (the what-if of 2026-12-06 13:42: "laying out the head
failed", ENOENT on a seed tree's classpath). The seed a layout reads is borrowed -- a use lock held, the tree checked
whole afterwards -- so eviction spares it, and a seed already gone is passed over for the next nearest."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.base.identity_context import Context  # noqa: E402
from identity_tooling.cache.identity_tree_eviction import LAST_USED, TreeEviction  # noqa: E402
from identity_tooling.cache.identity_trees import Trees  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402


class SeedsInOrder:
    """nearest() answers one tree after another, as the cache's candidates shrink when one is evicted."""

    def __init__(self, *trees: str) -> None:
        self.trees: List[str] = list(trees)

    def nearest(self, sha: str, target: str = "") -> str:
        return self.trees.pop(0) if self.trees else ""


class BorrowedSeedTest(unittest.TestCase):
    def setUp(self) -> None:
        self.clock = ManualClock()
        self.files = Files.in_memory("/cache", now=self.clock.wall)
        self.table = InMemoryLockTable()
        self.refs = "/cache/refs"

    def eviction(self, keep: int = 1) -> TreeEviction:
        return TreeEviction(self.files, Locks(self.table), self.refs, keep, 0, self.clock)

    def tree(self, name: str) -> str:
        self.clock.advance(1)
        self.files.write_text(f"{self.refs}/{name}/{LAST_USED}", "")
        return f"{self.refs}/{name}"

    def trees(self, seeds: SeedsInOrder, eviction: TreeEviction) -> Trees:
        ctx = Context({"KINOWO_IDENTITY_CACHE": "/cache"}, tempfile.gettempdir(), self.files)
        return Trees(ctx, Locks(self.table), seeds, eviction)  # type: ignore[arg-type]

    def test_a_borrowed_seed_survives_another_processes_eviction(self) -> None:
        seed = self.tree("seed")
        self.tree("b")
        self.tree("new")
        trees = self.trees(SeedsInOrder(seed), self.eviction())
        self.assertEqual(seed, trees.borrowed_seed("sha", "/cache/refs/sha"))
        self.files.write_text(f"/cache/locks/use-seed-{machine.own_pid()}.flock", "")  # the kernel table's file, which the in-memory one has no listing of
        removed = self.eviction(keep=1).evict("new")  # another process: its own Locks, the one table
        self.assertEqual((["b"], True), (removed, self.files.is_dir(seed)))

    def test_a_seed_evicted_before_it_was_borrowed_gives_way_to_the_next_nearest(self) -> None:
        gone = f"{self.refs}/gone"
        seed = self.tree("seed")
        trees = self.trees(SeedsInOrder(gone, seed), self.eviction())
        self.assertEqual(seed, trees.borrowed_seed("sha", "/cache/refs/sha"))
        self.assertFalse(self.files.exists(gone), "borrowing a vanished tree must not create it")

    def test_this_checkout_as_the_seed_is_no_cache_tree_and_is_taken_as_it_is(self) -> None:
        trees = self.trees(SeedsInOrder("/repo"), self.eviction())
        self.assertEqual("/repo", trees.borrowed_seed("sha", "/cache/refs/sha"))

    def test_no_compiled_tree_left_is_no_seed(self) -> None:
        self.assertEqual("", self.trees(SeedsInOrder(), self.eviction()).borrowed_seed("sha", "/cache/refs/sha"))


if __name__ == "__main__":
    unittest.main()
