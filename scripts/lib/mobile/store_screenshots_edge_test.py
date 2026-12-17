#!/usr/bin/env python3
"""The store-screenshot engine's decisions over a fake Edge (store_screenshots_common.py): the backend retried,
the city looked up, the area count told, the ranking, the preview. No network, disk or clock is touched.
Run: python3 scripts/lib/mobile/store_screenshots_edge_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, Iterable, List, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import store_screenshots_common as common  # noqa: E402


class FakeEdge(common.Edge):
    """An Edge answering `fetch_json` from `answers` (an Exception value raised), recording naps, directories, opens."""

    def __init__(self, answers: Dict[str, object], env: Dict[str, str] | None = None) -> None:
        super().__init__(env if env is not None else {"STORE_API_BASE": "http://b"})
        self.answers, self.asked, self.naps, self.opened = dict(answers), [], [], []
        self.opener = True

    def fetch_json(self, url: str, timeout: float) -> object:
        self.asked.append(url)
        answer = self.answers[url]
        if isinstance(answer, Exception):
            raise answer
        return answer

    def nap(self, seconds: float) -> None:
        self.naps.append(seconds)

    def make_directory(self, path: str) -> str:
        return path

    def next_shot_number(self, directory: str) -> int:
        return 5

    def existing(self, paths: Iterable[str]) -> List[str]:
        return list(paths)

    def has_opener(self) -> bool:
        return self.opener

    def run_opener(self, noise: str, shots: Sequence[str]) -> None:
        self.opened.append(list(shots))


CATALOG = {"cities": [{"slug": "leeds", "name": "Leeds", "country": "uk"}, {"slug": "york", "name": "York", "country": "uk"},
                      {"slug": "paris", "name": "Paris", "country": "fr"}]}


class BackendTest(unittest.TestCase):
    def test_a_failing_read_is_retried_with_a_nap_and_the_last_failure_is_raised(self) -> None:
        edge = FakeEdge({"http://b/x": OSError("down")})
        with self.assertRaises(OSError):
            common.get(edge, "http://b/x", tries=3)
        self.assertEqual(([1.5, 1.5], 3), (edge.naps, len(edge.asked)))

    def test_one_try_raises_at_once_without_a_nap(self) -> None:
        edge = FakeEdge({"http://b/x": OSError("down")})
        with self.assertRaises(OSError):
            common.get(edge, "http://b/x")
        self.assertEqual([], edge.naps)

    def test_the_answer_is_the_json(self) -> None:
        self.assertEqual({"a": 1}, common.get(FakeEdge({"http://b/x": {"a": 1}}), "http://b/x"))


class CityTest(unittest.TestCase):
    def edge(self, **more: object) -> FakeEdge:
        base = common.country_base({"STORE_API_BASE": "http://b"}, "uk")
        return FakeEdge({f"{base}/api/catalog": CATALOG, **{f"{base}/{k}": v for k, v in more.items()}})

    def test_a_city_is_found_by_name_or_slug_folded(self) -> None:
        self.assertEqual("leeds", common.city_slug(self.edge(), "uk", "LEEDS"))
        self.assertEqual("york", common.city_slug(self.edge(), "uk", "york"))

    def test_an_unknown_city_or_an_unreachable_catalog_has_no_slug(self) -> None:
        self.assertEqual("", common.city_slug(self.edge(), "uk", "Nowhere"))
        self.assertEqual("", common.city_slug(FakeEdge({}), "uk", "Leeds"))

    def test_the_area_count_is_the_areas_the_backend_lists(self) -> None:
        edge = self.edge(**{"leeds/api/cinemas": {"areas": ["N", "S"]}, "york/api/cinemas": {"areas": []}})
        self.assertEqual(2, common.city_area_count(edge, "uk", "Leeds"))
        self.assertEqual(0, common.city_area_count(edge, "uk", "York"))

    def test_a_failed_lookup_or_an_answer_that_is_no_object_is_minus_one(self) -> None:
        self.assertEqual(-1, common.city_area_count(self.edge(**{"leeds/api/cinemas": OSError("x")}), "uk", "Leeds"))
        self.assertEqual(-1, common.city_area_count(self.edge(**{"leeds/api/cinemas": [1]}), "uk", "Leeds"))


class PreviewTest(unittest.TestCase):
    def test_shots_are_opened_when_there_is_an_opener(self) -> None:
        edge = FakeEdge({})
        common.open_preview(edge, "/noise", ["a.png"])
        self.assertEqual([["a.png"]], edge.opened)

    def test_nothing_is_opened_without_shots_or_without_an_opener(self) -> None:
        edge = FakeEdge({})
        common.open_preview(edge, "/noise", [])
        edge.opener = False
        common.open_preview(edge, "/noise", ["a.png"])
        self.assertEqual([], edge.opened)


if __name__ == "__main__":
    unittest.main()
