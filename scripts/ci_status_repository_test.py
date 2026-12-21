#!/usr/bin/env python3
"""scripts/ci_status.py's pure environment readers: the repository, the gh binary, the cache directory."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_status  # noqa: E402


class RepositoryTest(unittest.TestCase):
    def test_kinowo_gh_repo_wins_then_kinowo_repo_then_the_default(self) -> None:
        self.assertEqual("a/b", ci_status.repository_of({"KINOWO_GH_REPO": "a/b", "KINOWO_REPO": "c/d"}))
        self.assertEqual("c/d", ci_status.repository_of({"KINOWO_REPO": "c/d"}))
        self.assertEqual("pawelkrupinski/movies", ci_status.repository_of({}))

    def test_gh_binary_and_cache_directory_default_when_unset(self) -> None:
        self.assertEqual("gh", ci_status.gh_binary({}))
        self.assertEqual("/x/gh", ci_status.gh_binary({"KINOWO_GH": "/x/gh"}))
        self.assertEqual("/c", ci_status.cache_dir({"CI_STATUS_CACHE_DIR": "/c"}))
        self.assertTrue(ci_status.cache_dir({}).endswith("/.cache/ci-status"))


if __name__ == "__main__":
    unittest.main()
