"""identity_tree_seeds.py: what a compiled tree's distance from a ref counts, and which modules a seed must not lend
their classes to (2026-12-30: a seed's http classes held clients/tools products of sources the ref no longer has, and the
worker compile failed on "value Spaces is not a member of clients.tools"). Real temporary git repositories: git's own
diff is the behaviour."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from typing import Mapping, Optional

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from harness.cli_harness import commit_files, scratch_git, scratch_repo  # noqa: E402
from identity_tooling.base.identity_context import Context  # noqa: E402
from identity_tooling.base.identity_tree_seeds import Seeds  # noqa: E402


class SeedDistanceTest(unittest.TestCase):
    def setUp(self) -> None:
        self.repo = scratch_repo(tempfile.mkdtemp(prefix="seeds-test-"))

    def git(self, *args: str) -> str:
        return scratch_git(self.repo, *args)

    def commit(self, files: Mapping[str, Optional[str]]) -> str:
        return commit_files(self.repo, files, "c")

    def seeds(self) -> Seeds:
        return Seeds(Context({}, self.repo))

    def test_a_changed_source_of_any_module_counts_not_only_the_listed_ones(self) -> None:
        self.commit({"http/src/main/A.scala": "a", "worker/src/main/W.scala": "w"})
        head = self.commit({"http/src/main/A.scala": "b", "base/src/main/B.scala": "b"})
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual(2, self.seeds().distance(self.repo, head))

    def test_a_module_whose_source_the_ref_lacks_lends_no_classes(self) -> None:
        self.commit({"http/src/main/A.scala": "a", "http/src/main/Old.scala": "o", "worker/src/main/W.scala": "w"})
        head = self.commit({"http/src/fixtures/Old.scala": "o"}, "http/src/main/Old.scala": None)
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual(["http"], self.seeds().modules_losing_sources(self.repo, head))

    def test_added_or_edited_sources_lose_no_module_its_classes(self) -> None:
        self.commit({"http/src/main/A.scala": "a"})
        head = self.commit({"http/src/main/A.scala": "b", "worker/src/main/New.scala": "n"})
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual([], self.seeds().modules_losing_sources(self.repo, head))


if __name__ == "__main__":
    unittest.main()
