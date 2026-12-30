"""identity_tree_seeds.py: what a compiled tree's distance from a ref counts, and which modules a seed must not lend
their classes to (2026-12-30: a seed's http classes held clients/tools products of sources the ref no longer has, and the
worker compile failed on "value Spaces is not a member of clients.tools"). Real temporary git repositories: git's own
diff is the behaviour."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.base.identity_context import Context  # noqa: E402
from identity_tooling.base.identity_tree_seeds import Seeds  # noqa: E402


class SeedDistanceTest(unittest.TestCase):
    def setUp(self) -> None:
        self.repo = tempfile.mkdtemp(prefix="seeds-test-")
        self.git("init", "-q")

    def git(self, *args: str) -> str:
        env = {**os.environ, "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t", "GIT_COMMITTER_NAME": "t",
               "GIT_COMMITTER_EMAIL": "t@t"}
        return subprocess.run(["git", "-C", self.repo, *args], check=True, capture_output=True, text=True,
                              env=env).stdout.strip()

    def commit(self, files: dict, removed: List[str] = []) -> str:  # noqa: B006 - read only
        for name, text in files.items():
            path = os.path.join(self.repo, name)
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w") as handle:
                handle.write(text)
        for name in removed:
            os.remove(os.path.join(self.repo, name))
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "c")
        return self.git("rev-parse", "HEAD")

    def seeds(self) -> Seeds:
        return Seeds(Context({}, self.repo))

    def test_a_changed_source_of_any_module_counts_not_only_the_listed_ones(self) -> None:
        self.commit({"http/src/main/A.scala": "a", "worker/src/main/W.scala": "w"})
        head = self.commit({"http/src/main/A.scala": "b", "base/src/main/B.scala": "b"})
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual(2, self.seeds().distance(self.repo, head))

    def test_a_module_whose_source_the_ref_lacks_lends_no_classes(self) -> None:
        self.commit({"http/src/main/A.scala": "a", "http/src/main/Old.scala": "o", "worker/src/main/W.scala": "w"})
        head = self.commit({"http/src/fixtures/Old.scala": "o"}, removed=["http/src/main/Old.scala"])
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual(["http"], self.seeds().modules_losing_sources(self.repo, head))

    def test_added_or_edited_sources_lose_no_module_its_classes(self) -> None:
        self.commit({"http/src/main/A.scala": "a"})
        head = self.commit({"http/src/main/A.scala": "b", "worker/src/main/New.scala": "n"})
        self.git("checkout", "-q", "HEAD~1")
        self.assertEqual([], self.seeds().modules_losing_sources(self.repo, head))


if __name__ == "__main__":
    unittest.main()
