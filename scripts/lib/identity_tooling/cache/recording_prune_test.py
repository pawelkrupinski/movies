"""recording_prune.plan and world_of: every rule of which cached recordings stay."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Mapping, Optional

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.cache.recording_prune import (  # noqa: E402
    COUNTRIES, DAY, Action, Held, Step, World, cited_of, exit_status, plan, tarballs, unverified, world_of)

NOW = 1_000 * DAY
ALL = frozenset(COUNTRIES)
PL = frozenset({"pl"})


def held(key: str, days: float = 30, corpora: frozenset[str] = PL, busy: bool = False,
         tarballs: Optional[Mapping[str, str]] = None) -> Held:
    return Held(key, trees=corpora, corpora=corpora, last_used=NOW - days * DAY, busy=busy, tarballs=tarballs or {})


def world(pinned: frozenset[str] = frozenset({"900"}), archived: frozenset[str] = frozenset(),
          cited: frozenset[str] = frozenset()) -> World:
    return World(pinned, frozenset({"950"}), archived, cited)


def step(h: Held, w: Optional[World] = None) -> Step:
    return plan([h], w or world(), NOW)[0]


class PlanTest(unittest.TestCase):
    def test_a_pin_is_kept_however_old(self) -> None:
        self.assertEqual(Action.KEEP, step(held("900", days=90)).action)

    def test_prod_latest_is_kept(self) -> None:
        self.assertEqual(Action.KEEP, step(held("950", days=90)).action)

    def test_the_newest_three_complete_recordings_are_kept_the_fourth_not(self) -> None:
        old = [held(str(run), days=90, corpora=ALL) for run in (101, 102, 103, 104)]
        actions = {s.key: s.action for s in plan(old, world(), NOW)}
        self.assertEqual({"101": Action.REMOVE, "102": Action.KEEP, "103": Action.KEEP, "104": Action.KEEP}, actions)

    def test_a_recording_lacking_a_country_is_not_complete(self) -> None:
        self.assertEqual(Action.REMOVE, step(held("104", days=90, corpora=ALL - {"es"})).action)

    def test_an_uncited_recording_unused_for_14_days_is_removed_one_used_since_kept(self) -> None:
        self.assertEqual(Action.REMOVE, step(held("500", days=14)).action)
        self.assertEqual(Action.KEEP, step(held("500", days=13)).action)

    def test_fills_go_after_7_days_unused_or_with_their_recording(self) -> None:
        kept = held("900", days=2)
        actions = {s.key: s.action for s in plan([kept, held("900-fills-1", days=7), held("900-fills-2", days=6)], world(), NOW)}
        self.assertEqual(Action.REMOVE, actions["900-fills-1"])
        self.assertEqual(Action.KEEP, actions["900-fills-2"])
        gone = plan([held("500", days=20), held("500-fills-1", days=2)], world(), NOW)
        self.assertEqual([Action.REMOVE, Action.REMOVE], [s.action for s in gone])

    def test_a_cited_recording_the_archive_lacks_is_archived_from_its_tarballs_first(self) -> None:
        tarballs = {"enrichment-pl-500.tar.zst": "/c/a/enrichment-pl-500.tar.zst", "scrapes-pl-500.tar.gz": "/c/a/s.tar.gz"}
        got = step(held("500", tarballs=tarballs), world(cited=frozenset({"500"}), archived=frozenset({"scrapes-pl-500.tar.gz"})))
        self.assertEqual(Action.ARCHIVE, got.action)
        self.assertEqual((("enrichment-pl-500.tar.zst", "/c/a/enrichment-pl-500.tar.zst"),), got.uploads)

    def test_a_cited_recording_the_archive_holds_whole_is_removed(self) -> None:
        archived = frozenset({"enrichment-pl-500.tar.zst", "scrapes-pl-500.tar.gz"})
        self.assertEqual(Action.REMOVE, step(held("500"), world(cited=frozenset({"500"}), archived=archived)).action)

    def test_a_cited_recording_with_no_tarball_of_a_missing_piece_is_kept(self) -> None:
        got = step(held("500", tarballs={"scrapes-pl-500.tar.gz": "/s"}), world(cited=frozenset({"500"})))
        self.assertEqual(Action.KEEP, got.action)
        self.assertIn("enrichment-pl-500", got.why)

    def test_an_uncited_recording_is_removed_unarchived(self) -> None:
        got = step(held("500", tarballs={"scrapes-pl-500.tar.gz": "/s"}), world(cited=frozenset({"501"})))
        self.assertEqual((Action.REMOVE, ()), (got.action, got.uploads))

    def test_a_directory_in_use_is_skipped(self) -> None:
        self.assertEqual(Action.SKIP, step(held("500", busy=True)).action)
        self.assertEqual(Action.SKIP, step(held("500-fills-1", days=0.5)).action)

    def test_no_world_removes_nothing(self) -> None:
        steps = plan([held("500", days=90), held("500-fills-1", days=90)], None, NOW)
        self.assertEqual([Action.KEEP, Action.KEEP], [s.action for s in steps])


class WorldTest(unittest.TestCase):
    PINS = {cc: "900 2026-12-21T00:00:00Z enrichment.tar.zst\n" for cc in COUNTRIES}
    LATEST = {cc: "950 2026-12-23T00:00:00Z x\n" for cc in COUNTRIES}
    MOVES = "2026-12-05T15:51:02Z\tpl\t573\t800\n2026-12-14T09:19:21Z\tpl\t800\t850\n"

    def test_the_pins_are_every_country_s_pin_and_its_newest_move_both_ends(self) -> None:
        got = world_of(self.PINS, self.MOVES, self.LATEST, [], frozenset())
        self.assertEqual(frozenset({"900", "800", "850"}), got.pinned if got else None)

    def test_an_unread_input_is_no_world(self) -> None:
        self.assertIsNone(world_of({**self.PINS, "es": ""}, self.MOVES, self.LATEST, [], frozenset()))
        self.assertIsNone(world_of(self.PINS, None, self.LATEST, [], frozenset()))
        self.assertIsNone(world_of(self.PINS, self.MOVES, {**self.LATEST, "uk": ""}, [], frozenset()))
        self.assertIsNone(world_of(self.PINS, self.MOVES, self.LATEST, None, frozenset()))
        self.assertIsNone(world_of(self.PINS, self.MOVES, self.LATEST, [], None))


class TarballsTest(unittest.TestCase):
    def test_kept_tarballs_take_their_archive_names(self) -> None:
        got = tarballs("500", ["enrichment-pl-500.tar.zst", "scrapes-de-500.tar.gz", "scrape-pl", "fill-pl-500-1.tar.zst"],
                       {"pl": ["scrapes-pl.tar.gz"], "uk": []})
        self.assertEqual({"enrichment-pl-500.tar.zst": "enrichment-pl-500.tar.zst", "scrapes-de-500.tar.gz": "scrapes-de-500.tar.gz",
                          "scrapes-pl-500.tar.gz": "scrape-pl/scrapes-pl.tar.gz"}, got)

    def test_an_upload_is_verified_only_at_its_size_and_digest(self) -> None:
        listed = [("a", 3, "sha256:aa"), ("b", 4, "sha256:bb"), ("c", 5, "sha256:xx")]
        self.assertEqual(["c", "d"], unverified([("a", 3, "aa"), ("b", 4, "bb"), ("c", 5, "cc"), ("d", 1, "dd")], listed))


class CitedTest(unittest.TestCase):
    def test_the_cited_runs_are_those_git_grep_matched_and_a_failed_grep_is_none(self) -> None:
        self.assertEqual(frozenset({"501"}), cited_of(["501", "502"], 0, "501\n501\n"))
        self.assertEqual(frozenset(), cited_of(["501"], 1, ""))
        self.assertIsNone(cited_of(["501"], 128, ""))

    def test_the_exit_is_1_when_inputs_were_unread_or_a_step_failed(self) -> None:
        self.assertEqual((1, 1, 0), (exit_status(None, []), exit_status(world(), ["500"]), exit_status(world(), [])))


if __name__ == "__main__":
    unittest.main()
