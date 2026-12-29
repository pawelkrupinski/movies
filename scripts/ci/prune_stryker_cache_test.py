#!/usr/bin/env python3
"""scripts/ci/prune_stryker_cache.py over an in-memory gh: only the entries beyond the newest N and older than the one
just saved go; a fresher concurrent entry and the saved one stay; another prefix is untouched; a failed list exits 1.
Run: python3 scripts/ci/prune_stryker_cache_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Any, Dict, List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import prune_stryker_cache  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from vcs.tool_github import GitHub, InMemoryGh  # noqa: E402

PREFIX = "stryker4s-compile-Linux-"
MB = 1_000_000


def entry(ident: int, key: str, day: int) -> Dict[str, Any]:
    return {"id": ident, "key": key, "createdAt": f"2026-12-{day:02d}T00:00:00Z", "sizeInBytes": 15 * MB}


def run(gh: InMemoryGh, saved: str, keep: int = 2):
    return prune_stryker_cache.prune(GitHub(gh, {}, Files.in_memory()), "o/r", PREFIX, saved, keep)


def keys(gh: InMemoryGh) -> List[str]:
    return sorted(c["key"] for c in gh.caches)


class PruneTest(unittest.TestCase):
    def test_deletes_all_but_the_newest_two_older_than_the_saved(self) -> None:
        gh = InMemoryGh(caches=[entry(i, f"{PREFIX}{i}", i) for i in range(1, 6)] + [entry(9, "sbt-target-Linux-x", 1)])
        code, text = run(gh, f"{PREFIX}5")
        self.assertEqual(0, code, text)
        self.assertEqual(["sbt-target-Linux-x", f"{PREFIX}4", f"{PREFIX}5"], keys(gh))
        self.assertIn("5 entries, 75.0 MB before; deleted 3; 2 entries, 30.0 MB after", text)

    def test_a_fresher_concurrent_entry_is_never_deleted(self) -> None:
        gh = InMemoryGh(caches=[entry(i, f"{PREFIX}{i}", i) for i in range(1, 6)])
        run(gh, f"{PREFIX}3", keep=1)  # saved is the 3rd; 4 and 5 are another run's, newer
        self.assertEqual([f"{PREFIX}3", f"{PREFIX}4", f"{PREFIX}5"], keys(gh))

    def test_nothing_is_deleted_when_the_saved_entry_is_not_listed(self) -> None:
        gh = InMemoryGh(caches=[entry(i, f"{PREFIX}{i}", i) for i in range(1, 6)])
        code, _ = run(gh, f"{PREFIX}missing")
        self.assertEqual(0, code)
        self.assertEqual(5, len(gh.caches))

    def test_a_failed_list_exits_1(self) -> None:
        class Broken(InMemoryGh):
            def cache_list(self, args):  # type: ignore[no-untyped-def, override]
                return type(super().cache_list(args))(1, "", "boom\n")
        code, _ = run(Broken(), f"{PREFIX}1")
        self.assertEqual(1, code)


if __name__ == "__main__":
    unittest.main()
