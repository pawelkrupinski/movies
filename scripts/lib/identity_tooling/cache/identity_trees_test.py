"""identity_trees.py: a seed read while another process evicts it (the what-if of 2026-12-06 13:42: "laying out the head
failed", ENOENT on a seed tree's classpath). The seed a layout reads is borrowed -- a use lock held, the tree checked
whole afterwards -- so eviction spares it, and a seed already gone is passed over for the next nearest."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from typing import List, Sequence

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.base.identity_context import Context, Failed  # noqa: E402
from identity_tooling.cache.identity_tree_eviction import LAST_USED, TreeEviction  # noqa: E402
from identity_tooling.cache.identity_trees import MachineCommands, Trees  # noqa: E402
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

    def modules_losing_sources(self, tree: str, sha: str) -> List[str]:
        return []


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
        return Trees(ctx, Locks(self.table), seeds, eviction, MachineCommands())  # type: ignore[arg-type]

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


class RecordedCommands:
    """tar, cp and zinc_orphans as scripted statuses: the argv each was asked."""

    def __init__(self, *statuses: int) -> None:
        self.statuses, self.asked = list(statuses), []  # type: List[int], List[List[str]]

    def pid(self) -> int:
        return 7

    def status(self, argv: Sequence[str], quiet_errors: bool = False) -> int:
        self.asked.append(list(argv))
        return self.statuses.pop(0) if self.statuses else 0


class DroppingToolsTest(unittest.TestCase):
    """What a layout does with this checkout's tool files and a seed's builds, on an in-memory disk."""

    def setUp(self) -> None:
        self.files = Files.in_memory("/", now=lambda: 500.0)
        self.commands = RecordedCommands()
        ctx = Context({"KINOWO_IDENTITY_CACHE": "/cache"}, "/repo", self.files)
        eviction = TreeEviction(self.files, Locks(InMemoryLockTable()), "/cache/refs", 1, 0, ManualClock())
        self.trees = Trees(ctx, Locks(InMemoryLockTable()), SeedsInOrder(), eviction, self.commands)  # type: ignore[arg-type]

    def test_a_tool_file_is_copied_when_it_differs_and_left_alone_when_the_same(self) -> None:
        self.files.write_text("/repo/tool.py", "new")
        self.files.write_text("/repo/same.py", "same")
        self.files.write_text("/tree/same.py", "same")
        self.files.write_text("/tree/tool.py", "old")
        self.files.disk.stamps["/tree/same.py"] = 1.0  # type: ignore[attr-defined]
        self.trees.drop_tools("/tree", ["tool.py", "same.py"])
        self.assertEqual(("new", 1.0), (self.files.read_text("/tree/tool.py"), self.files.mtime("/tree/same.py")))

    def test_a_tool_file_the_checkout_lacks_is_said_and_the_drop_goes_on(self) -> None:
        self.files.write_text("/repo/b.py", "b")
        self.trees.drop_tools("/tree", ["a.py", "b.py"])
        self.assertEqual("b", self.files.read_text("/tree/b.py"))

    def test_a_seeds_classes_are_older_than_a_tool_file_that_differs_from_the_seeds_and_the_marker_goes(self) -> None:
        self.files.write_text("/seed/t.py", "seeded")
        self.files.write_text("/tree/t.py", "changed")
        self.files.write_text("/tree/u.py", "u")
        self.files.write_text("/seed/u.py", "u")
        self.files.write_text("/tree/target/identity-tools/seed", "/seed\n")
        for path in ("/tree/t.py", "/tree/u.py"):
            self.files.disk.stamps[path] = 1.0  # type: ignore[attr-defined]
        self.trees.touch_recompiled("/tree", ["t.py", "u.py"])
        self.assertEqual((500.0, 1.0, False), (self.files.mtime("/tree/t.py"), self.files.mtime("/tree/u.py"),
                                              self.files.exists("/tree/target/identity-tools/seed")))

    def test_a_modules_build_is_cloned_and_copied_plain_where_the_clone_fails(self) -> None:
        self.files.make_directories("/seed/worker/target")
        self.files.make_directories("/part/worker/src")
        self.commands.statuses = [1, 0]
        self.trees.copy_builds("/seed", "/part")
        self.assertEqual([["cp", "-cR", "/seed/worker/target", "/part/worker/target"],
                          ["cp", "-R", "/seed/worker/target", "/part/worker/target"]], self.commands.asked)

    def test_a_module_that_lost_sources_since_the_seed_is_not_cloned(self) -> None:
        for module in ("http", "worker"):
            self.files.make_directories(f"/seed/{module}/target")
            self.files.make_directories(f"/part/{module}/src")
        self.trees.copy_builds("/seed", "/part", ["http"])
        self.assertEqual([["cp", "-cR", "/seed/worker/target", "/part/worker/target"]], self.commands.asked)

    def test_an_archive_that_fails_to_extract_is_a_failed_layout_and_its_tarball_is_removed(self) -> None:
        self.commands.statuses = [1]
        self.files.write_text("/d.tar-7", "x")
        git = type("Git", (), {"ok": lambda *_a, **_k: True})()
        self.trees.ctx.git = lambda: git  # type: ignore[method-assign,assignment]
        with self.assertRaises(Failed):
            self.trees.archive_into("/d", "sha", ["p"])
        self.assertFalse(self.files.exists("/d.tar-7"))
        self.assertEqual([["tar", "-x", "-C", "/d", "-f", "/d.tar-7"]], self.commands.asked)


if __name__ == "__main__":
    unittest.main()
