#!/usr/bin/env python3
"""The pure helpers of trend_github.py: where the cache lives, which token is used, how `gh api -i`'s output splits."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Any, Callable, List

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


class PagesTest(unittest.TestCase):
    def test_a_response_is_its_decoded_body_and_the_next_link(self) -> None:
        link = '<https://api.github.com/x?page=2>; rel="next"'
        self.assertEqual(({"a": 1}, "https://api.github.com/x?page=2"), tg.page_of(b'{"a": 1}', link, False))
        self.assertEqual((b"raw", None), tg.page_of(b"raw", "", True))
        self.assertEqual((None, None), tg.page_of(b"", "", False))

    def test_one_request_for_a_raw_download_or_one_page_and_more_pages_until_the_cap(self) -> None:
        self.assertTrue(tg.single_document(True, 5))
        self.assertTrue(tg.single_document(False, 1))
        self.assertFalse(tg.single_document(False, 2))
        self.assertTrue(tg.more_pages("next", [1], 2))
        self.assertFalse(tg.more_pages("next", [1, 2], 2))
        self.assertFalse(tg.more_pages(None, [], 2))

    def test_a_runs_jobs_cache_name_follows_its_attempt(self) -> None:
        self.assertEqual("jobs-7-1.json", tg.jobs_cache_name({"id": 7}))
        self.assertEqual("jobs-7-3.json", tg.jobs_cache_name({"id": 7, "run_attempt": 3}))
        self.assertEqual(["a", "b"], tg.job_items([{"jobs": ["a"]}, {"jobs": ["b"]}]))

    def test_only_a_completed_runs_jobs_are_read_through_the_cache(self) -> None:
        class Hub(tg.GitHub):
            def cached(self, name: str, compute: Callable[[], Any]) -> Any:
                return ["cached " + name]

            def _fetch_jobs(self, run: tg.Record) -> List[tg.Record]:
                return [{"fetched": run["id"]}]

        hub = Hub("o/r", {}, cache_dir="/nonexistent", token="t")
        self.assertEqual(["cached jobs-7-1.json"], hub.jobs({"id": 7, "status": "completed"}))
        self.assertEqual([{"fetched": 7}], hub.jobs({"id": 7, "status": "in_progress"}))

    def test_metrics_lines_count_only_when_one_names_a_runner(self) -> None:
        self.assertIsNone(tg.named_runner([{"x": 1}]))
        self.assertEqual([{"runner_name": "r"}], tg.named_runner([{"runner_name": "r"}]))
        self.assertEqual({"a": [1]}, tg.with_lines([("a", [1]), ("b", None)]))


if __name__ == "__main__":
    unittest.main()
