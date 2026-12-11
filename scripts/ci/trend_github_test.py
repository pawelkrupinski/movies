#!/usr/bin/env python3
"""The pure helpers of trend_github.py: where the cache lives, which token is used, how `gh api -i`'s output splits."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import trend_github as tg  # noqa: E402


class TrendGithubPureTest(unittest.TestCase):
    def test_cache_dir_prefers_the_timings_cache_then_the_state_directory_then_xdg(self) -> None:
        self.assertEqual("/c", tg.cache_dir_in({"CI_TIMINGS_CACHE": "/c", "STATE_DIRECTORY": "/s"}))
        self.assertEqual("/s/cache", tg.cache_dir_in({"STATE_DIRECTORY": "/s:/t"}))
        self.assertEqual("/x/ci-timings", tg.cache_dir_in({"XDG_CACHE_HOME": "/x"}))

    def test_a_given_token_wins_even_when_empty_else_gh_token_then_github_token(self) -> None:
        env = {"GH_TOKEN": "g", "GITHUB_TOKEN": "h"}
        self.assertEqual("t", tg.token_in(env, "t"))
        self.assertEqual("", tg.token_in(env, ""))
        self.assertEqual("g", tg.token_in(env, None))
        self.assertEqual("h", tg.token_in({"GITHUB_TOKEN": "h"}, None))
        self.assertIsNone(tg.token_in({}, None))

    def test_a_response_splits_into_body_and_link_with_either_line_ending(self) -> None:
        self.assertEqual((b'{"a":1}', ' <u>; rel="next"'), tg.split_response(b'HTTP/2 200\r\nLink: <u>; rel="next"\r\n\r\n{"a":1}'))
        self.assertEqual((b"body", ""), tg.split_response(b"HTTP/2 200\n\nbody"))

    def test_a_runs_listing_names_its_filters_and_the_runs_are_cut_to_the_limit(self) -> None:
        self.assertEqual("actions/runs?per_page=100&status=completed", tg.runs_path(None, None, None, "completed"))
        self.assertEqual("actions/workflows/ci.yml/runs?per_page=100&status=queued&branch=main&created=%3E%3D2026-11-01",
                         tg.runs_path("ci.yml", "main", ">=2026-11-01", "queued"))
        pages = [{"workflow_runs": [1, 2]}, {"workflow_runs": [3]}]
        self.assertEqual([1, 2, 3], tg.runs_in(pages, None))
        self.assertEqual([1, 2], tg.runs_in(pages, 2))


if __name__ == "__main__":
    unittest.main()
