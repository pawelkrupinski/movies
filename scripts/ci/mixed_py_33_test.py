#!/usr/bin/env python3
"""The pure decisions split out of archive_recording, identity_takes_check_verdict, run_drift_row, population_walk_base,
trend_github and record_country_fixture: each over values already read, so a case needs no release, runner or disk.

    python3 scripts/ci/mixed_py_33_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib"), os.path.join(os.path.dirname(os.path.dirname(HERE)), ".github", "scripts")]
import archive_recording  # noqa: E402
import identity_takes_check_verdict as verdict  # noqa: E402
import population_walk_base  # noqa: E402
import record_country_fixture  # noqa: E402
import run_drift_row  # noqa: E402
import trend_github  # noqa: E402

RELEASES = ("convergence-fixtures", "identity-recordings")


class TreePlan(unittest.TestCase):
    def plan(self, source: dict[str, str], archived: dict[str, str]) -> tuple[str, str, bool]:
        return archive_recording.tree_plan("uk", "7", RELEASES, source, archived)

    def test_a_tree_the_archive_lacks_is_copied_in_silence(self) -> None:
        self.assertEqual(("", "enrichment-uk-7.tar.zst", True), self.plan({"enrichment-uk-7.tar.zst": "5"}, {}))

    def test_a_tree_the_archive_holds_at_the_same_size_is_said_archived(self) -> None:
        asset = {"enrichment-uk-7.tar.zst": "5"}
        self.assertEqual(("  enrichment-uk-7.tar.zst: archived already", "", True), self.plan(asset, asset))
        self.assertEqual("enrichment-uk-7.tar.zst", self.plan(asset, {"enrichment-uk-7.tar.zst": "4"})[1])

    def test_a_tree_only_the_archive_holds_is_held(self) -> None:
        said, copy, held = self.plan({}, {"enrichment-uk-7.tar.gz": "5"})
        self.assertEqual(("", True), (copy, held))
        self.assertIn("only in identity-recordings already", said)

    def test_a_recording_without_the_country_is_skipped(self) -> None:
        said, copy, held = self.plan({"enrichment-pl-7.tar.zst": "5"}, {})
        self.assertEqual(("", False), (copy, held))
        self.assertIn("convergence-fixtures holds no enrichment-uk-7", said)


class ShadowDecisions(unittest.TestCase):
    def test_the_takes_are_unknown_when_the_check_failed_or_a_takes_diff_could_not_run(self) -> None:
        self.assertEqual("unmoved", verdict.moved_actual(0, "unmoved\n", (0, 0)))
        self.assertEqual("unknown", verdict.moved_actual(1, "unmoved\n", (0, 0)))
        self.assertEqual("unknown", verdict.moved_actual(0, "unmoved\n", (0, 2)))

    def test_only_a_skip_over_moved_takes_disagrees(self) -> None:
        self.assertFalse(verdict.gate_agrees("SKIP", "moved"))
        self.assertTrue(verdict.gate_agrees("SKIP", "unmoved"))
        self.assertTrue(verdict.gate_agrees("RUN", "moved"))

    def test_the_unsound_annotation_names_the_takes_and_the_reasons(self) -> None:
        self.assertEqual([], verdict.unsound_error("uk", True, "moved", "r.txt"))
        [error] = verdict.unsound_error("uk", False, "moved", "r.txt")
        self.assertEqual("::error title=takes skip gate (uk)::the gate said SKIP but the takes were moved -- the gate is "
                         "unsound; see r.txt", error)


class LegPlan(unittest.TestCase):
    ENV = {"DRIFT_ROW": "takes-drift", "DRIFT_GROUP": "2", "DRIFT_PINS": "7,", "GITHUB_SHA": "headsha"}

    def test_the_seeds_a_picker_listed_become_one_comma_list_and_the_check(self) -> None:
        leg = run_drift_row.leg_plan(self.ENV, "uk", "false", "/t/d", "11 12\n")
        self.assertEqual(("11 12", "11,12", "", [run_drift_row.DRIFT_CHECK, "uk", "/t/d"]),
                         (leg.seeds, leg.seed, leg.refusal, list(leg.check)))
        self.assertEqual({"DRIFT_SEED_LIST": "11 12", "DRIFT_SEED": "11,12"}, leg.extra)
        self.assertIn("takes-drift (uk) replays its fixed seed(s) 11 12 (group '2', pins '7,'", leg.announcement)

    def test_no_seed_is_a_refusal(self) -> None:
        self.assertIn("no seed for takes-drift from pins '7,'", run_drift_row.leg_plan(self.ENV, "uk", "false", "/t/d", "\n").refusal)

    def test_an_aa_pass_replays_at_the_head_and_a_profile_wraps_the_check(self) -> None:
        leg = run_drift_row.leg_plan({**self.ENV, "DRIFT_ROW": "takes-drift-aa-pass1"}, "uk", "true", "/t/d", "1")
        self.assertEqual({"DRIFT_BASE": "headsha", "DRIFT_STORE": "", "DRIFT_SEED_LIST": "1", "DRIFT_SEED": "1"}, dict(leg.extra))
        self.assertEqual(["bash", "-c", '. "$0"; exec "$@"', run_drift_row.JFR, run_drift_row.DRIFT_CHECK, "uk", "/t/d"],
                         list(leg.check))


class WalkedParts(unittest.TestCase):
    def test_each_slice_takes_its_notes_and_rows(self) -> None:
        walked = ["# a: FAILED", "b\tx", "a\ty", "# b: ok"]
        self.assertEqual([("a", ["# a: FAILED", "a\ty"]), ("b", ["b\tx", "# b: ok"]), ("c", [])],
                         population_walk_base.walked_parts(walked, ["a", "b", "c"]))


class MetricsArtifacts(unittest.TestCase):
    def test_expired_and_foreign_artifacts_are_left_out(self) -> None:
        prefix = trend_github.METRICS_ARTIFACT_PREFIX
        pages = [{"artifacts": [{"name": prefix + "1"}, {"name": prefix + "2", "expired": True}]},
                 {"artifacts": [{"name": "other"}]}, {}]
        self.assertEqual([{"name": prefix + "1"}], trend_github.metrics_artifacts(pages))

    def test_only_a_completed_run_is_cached_by_its_attempt(self) -> None:
        self.assertEqual("metrics2-5-2.json", trend_github.metrics_cache_name({"id": 5, "status": "completed", "run_attempt": 2}))
        self.assertEqual("metrics2-5-1.json", trend_github.metrics_cache_name({"id": 5, "status": "completed"}))
        self.assertEqual("", trend_github.metrics_cache_name({"id": 5, "status": "in_progress"}))


class StartRefusal(unittest.TestCase):
    KEYS = {"TMDB_API_KEY": "t", "DECODO_PROXY_USER": "u", "DECODO_PROXY_PASS": "p"}

    def test_a_missing_key_is_named(self) -> None:
        self.assertIn("Missing required key(s): DECODO_PROXY_PASS", record_country_fixture.start_refusal({**self.KEYS, "DECODO_PROXY_PASS": ""}))

    def test_an_unknown_country_is_refused_and_an_unset_one_is_poland(self) -> None:
        self.assertEqual("KINOWO_COUNTRY='xx' is not one of pl|de|uk|us|es.",
                         record_country_fixture.start_refusal({**self.KEYS, "KINOWO_COUNTRY": "xx"}))
        self.assertEqual("", record_country_fixture.start_refusal(self.KEYS))


if __name__ == "__main__":
    unittest.main()
