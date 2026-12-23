#!/usr/bin/env python3
"""The offline half of bin/backtest-alerts: the decisions it makes about a series it was handed.

The script itself needs the fleet's Prometheus, which CI cannot reach. What it DECIDES from what it
fetches -- which identifiers in an expression are metrics, when a `for:` hold completes, what counts
as an episode, when a metric was rolled out rather than published intermittently, and which alerts
are noisy or dead -- is pure, and is pinned here so bin/check can run it offline.

Run: python3 infra/test/test_backtest_alerts.py
"""

import argparse
import contextlib
import importlib.machinery
import importlib.util
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
_PATH = os.path.join(os.path.dirname(HERE), "bin", "backtest-alerts")
_LOADER = importlib.machinery.SourceFileLoader("backtest_alerts", _PATH)
_SPEC = importlib.util.spec_from_loader("backtest_alerts", _LOADER)
bt = importlib.util.module_from_spec(_SPEC)
_LOADER.exec_module(bt)

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
from seams.tool_clock import ManualClock, SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, RecordingRunner, SubprocessRunner  # noqa: E402

FILES = Files.here()

BUDGET = {"days": 14, "max_firing_fraction": 0.05, "max_episodes_per_week": 7, "min_judged_days": 7}


def grid(n, step=60):
    return [i * step for i in range(n)]


class MetricNames(unittest.TestCase):
    def test_reads_selectors_and_ignores_functions_keywords_and_labels(self):
        expr = ('sum by (country, service) (rate(kinowo_a_total{job="x", le=~"1|2"}[5m])) '
                '/ on (country) group_left(city) kinowo_b > 0.5 and on() up == 1 '
                'unless absent(kinowo_c offset 1h) or vector(0)')
        self.assertEqual(bt.metric_names(expr), {"kinowo_a_total", "kinowo_b", "up", "kinowo_c"})

    def test_a_name_matcher_is_a_metric_and_a_name_regex_is_not(self):
        self.assertEqual(bt.metric_names('{__name__="foo_total", job="a"} + {__name__=~"bar_.*"}'),
                         {"foo_total"})

    def test_strings_and_durations_are_not_metrics(self):
        expr = 'label_replace(up, "dst", "$1", "instance", "(.*):.*") and max_over_time(x[1h:5m])'
        self.assertEqual(bt.metric_names(expr), {"up", "x"})

    def test_words_in_a_promql_comment_are_not_metrics(self):
        # ReadModelServingDiffersFromCorpus explains its carve-out in `#` lines inside `expr`; the
        # 2026-09-25 run listed "Some", "city", "hours", "two"... as its missing metrics, which
        # would call the rule DEAD in any fortnight it stayed quiet. A `#` in a string is no comment.
        expr = ('up{job="a#b"}\n'
                '  # Some city\'s difference is not excused: two hours (the CAP)\n'
                '  and on (country) kinowo_c # trailing note_total\n')
        self.assertEqual(bt.metric_names(expr), {"up", "kinowo_c"})

    def test_the_flux_gauge_that_never_existed_is_named(self):
        # The dead rules FluxReconciliationFailing & co. selected this; the dead check needs it.
        expr = 'max by (kind, name) (gotk_reconcile_condition{type="Ready",status="False"} == 1)'
        self.assertEqual(bt.metric_names(expr), {"gotk_reconcile_condition"})


class ForHold(unittest.TestCase):
    def test_fires_only_once_the_run_is_as_old_as_the_hold(self):
        g = grid(10)
        present = set(g[2:8])  # 120 .. 420
        self.assertEqual(sorted(bt.firing_steps(present, g, hold=180)), [300, 360, 420])

    def test_a_gap_resets_the_hold(self):
        g = grid(12)
        present = set(g[0:4]) | set(g[5:12])
        # 0..180 is a run of 180s: fires at 180. The gap at 240 resets; 300..660 fires from 480.
        self.assertEqual(sorted(bt.firing_steps(present, g, hold=180)), [180, 480, 540, 600, 660])

    def test_zero_hold_fires_on_every_sample(self):
        g = grid(5)
        self.assertEqual(bt.firing_steps({60, 180}, g, hold=0), {60, 180})

    def test_keep_firing_for_bridges_a_short_gap(self):
        g = grid(8)
        present = {0, 60, 120, 300, 360}
        self.assertEqual(sorted(bt.firing_steps(present, g, hold=0, keep_firing_for=120)),
                         [0, 60, 120, 180, 240, 300, 360, 420])


class Summarise(unittest.TestCase):
    def test_counts_the_union_of_series_as_one_alert(self):
        g = grid(10)
        stats = bt.summarise({"a": {0, 60, 120}, "b": {120, 180}, "c": {480}}, g, 0, 0, 0)
        self.assertEqual(stats["episodes"], 2)  # 0..180 and 480
        self.assertEqual(stats["series_episodes"], 3)
        self.assertEqual(stats["peak_series"], 2)
        self.assertAlmostEqual(stats["firing_fraction"], 5 / 10.0)

    # Alert backtest #1: eleven alerts failed as noisy with only their longest episode kept, so whether each
    # firing was a real incident (catalogue it), a rule meaning the wrong thing (fix it) or a fair rate (budget
    # it) could not be told from the run. Every series' firing outside the catalogued incidents is now kept.
    def test_each_series_firing_outside_the_incidents_is_kept_as_evidence(self):
        g = grid(10)
        stats = bt.summarise({'{"host":"a"}': {0, 60, 120}, '{"host":"b"}': {120, 180}, '{"host":"c"}': {480}},
                             g, 0, 0, 0, excused=[(480, 540)])
        self.assertEqual(stats["series_runs"], [('{"host":"a"}', 0, 120), ('{"host":"b"}', 120, 180)])

    def test_a_noisy_alert_reports_its_episodes_by_start_capped(self):
        stats = {"series_runs": [('{"host":"b"}', 120, 180), ('{"host":"a"}', 0, 120), ('{"host":"c"}', 300, 360)]}
        self.assertEqual(bt.noisy_episodes(stats, limit=2), (3, [
            {"series": {"host": "a"}, "from": bt.iso(0), "to": bt.iso(120)},
            {"series": {"host": "b"}, "from": bt.iso(120), "to": bt.iso(180)}]))

    def test_the_lead_in_ages_the_hold_but_is_not_counted(self):
        g = grid(10)  # the window opens at 300
        stats = bt.summarise({"a": set(g)}, g, hold=240, keep_firing_for=0, window_start=300)
        self.assertAlmostEqual(stats["firing_fraction"], 1.0)

    def test_an_expected_incident_is_reported_but_excused_from_the_budget(self):
        g = grid(10)
        stats = bt.summarise({"a": set(g[0:6])}, g, 0, 0, 0, excused=[(0, 300)])
        self.assertAlmostEqual(stats["firing_fraction"], 0.6)
        self.assertEqual(stats["budget_firing_fraction"], 0.0)
        self.assertEqual(stats["budget_episodes"], 0)


class Rollout(unittest.TestCase):
    def test_a_metric_that_appears_and_stays_was_rolled_out(self):
        g = grid(100)
        self.assertEqual(bt.rollout_start(set(g[40:]), g), g[40])

    def test_a_metric_present_from_the_start_was_not(self):
        g = grid(100)
        self.assertIsNone(bt.rollout_start(set(g), g))

    def test_a_metric_published_intermittently_is_not_a_rollout(self):
        g = grid(100)
        self.assertIsNone(bt.rollout_start(set(g[40:45]) | set(g[80:85]), g))

    # Alert backtest #3 (run 44420765653): CoreDnsMetricsAbsent and IdentityRetainedSizeAbsent still failed after the
    # selector rollouts, because their metrics were listed as conditional_metrics -- excused from rollout clipping
    # -- while their exporters waited to be deployed, and the entries outlived the deploys (11-12, 11-07).
    def test_a_conditional_metric_rolled_out_in_the_window_is_a_stale_entry(self):
        problems = bt.stale_conditional_metrics({"coredns_dns_responses_total": 1762951560}, {"coredns_dns_responses_total"})
        self.assertEqual(len(problems), 1)
        self.assertIn("coredns_dns_responses_total", problems[0])
        self.assertIn("strike", problems[0])

    def test_a_scoped_run_judges_only_the_conditional_metrics_its_alerts_read(self):
        conditional = {"coredns_dns_responses_total": {}, "mongodb_collstats_storageStats_count": {}, "never_seen": {}}
        existing = {"coredns_dns_responses_total", "mongodb_collstats_storageStats_count", "up"}
        alerts = {"CoreDnsMetricsAbsent": {"expr": "absent(coredns_dns_responses_total)"},
                  "HostDown": {"expr": "up == 0"}}
        self.assertEqual(bt.conditional_metrics_to_check(conditional, existing, alerts),
                         {"coredns_dns_responses_total", "mongodb_collstats_storageStats_count"})
        self.assertEqual(bt.conditional_metrics_to_check(conditional, existing, alerts, ["CoreDnsMetricsAbsent"]),
                         {"coredns_dns_responses_total"})
        self.assertEqual(bt.conditional_metrics_to_check(conditional, existing, alerts, ["HostDown"]), set())

    def test_a_conditional_metric_that_comes_and_goes_is_not_stale(self):
        self.assertEqual(bt.stale_conditional_metrics({}, {"kinowo_worker_http_circuit_open"}), [])

    # Alert backtest #1 (run 44404703989): CoreDnsMetricsAbsent and IdentityRetainedSizeAbsent "fired" until the
    # SELECTOR they read appeared (11-12, 11-07) and production never fired them: their metric NAMES were present
    # from the start under other labels (another job, other collections), so a rollout read by name alone missed it.
    def test_a_selector_the_rule_reads_is_watched_for_a_rollout_beside_its_bare_name(self):
        expr = ('absent(coredns_dns_responses_total{job="coredns"})\n or\n'
                ' absent(coredns_proxy_request_duration_seconds_count{job="coredns"})')
        self.assertEqual(bt.rollout_queries(expr, {"coredns_dns_responses_total",
                                                   "coredns_proxy_request_duration_seconds_count"}, set()),
                         {"coredns_dns_responses_total", "coredns_proxy_request_duration_seconds_count",
                          'coredns_dns_responses_total{job="coredns"}',
                          'coredns_proxy_request_duration_seconds_count{job="coredns"}'})

    def test_a_selector_rolled_out_under_a_name_present_all_along_is_found(self):
        start, step = 0, 900
        end = start + 99 * step
        g = bt.grid_of(start, end, step)
        asked = []

        class Prom(object):
            def presence(self, expr, start, end, step, chunk=86400):
                asked.append(expr)
                late = 'collection="identity_retained"' in expr
                return {"k": set(g[40:]) if late else set(g)}
        selector = 'mongodb_collstats_storageStats_storageSize{collection="identity_retained"}'
        rollouts = bt.metric_rollouts(Prom(), {"mongodb_collstats_storageStats_storageSize", selector}, start, end, 2, bt.History())
        self.assertEqual(rollouts, {selector: g[40]})
        self.assertIn("count(%s)" % selector, asked)


def stats(fraction=0.0, episodes=0, returned=True, days=14):
    return {"firing_fraction": fraction, "episodes": episodes, "budget_firing_fraction": fraction,
            "budget_episodes": episodes, "returned_data": returned, "days": days}


class Verdict(unittest.TestCase):
    def test_the_mongod_no_primary_shape_is_noisy(self):
        status, problem = bt.verdict(stats(1.0, 1), BUDGET, {}, [], True)
        self.assertEqual(status, "noisy")
        self.assertIn("100.0%", problem)

    def test_the_image_policy_flapping_shape_is_noisy_by_episode_count(self):
        status, problem = bt.verdict(stats(0.04, 30), BUDGET, {}, [], True)
        self.assertEqual(status, "noisy")
        self.assertIn("30 distinct times", problem)

    def test_an_allowlisted_noisy_alert_does_not_fail(self):
        self.assertEqual(bt.verdict(stats(1.0, 1), BUDGET, {"noisy": True, "reason": "r"}, [], True),
                         ("noisy", None))

    # Alert backtest #5 (run 44459271435): six landed harness fixes later the check still failed alerts it had watched
    # for under three days -- CiJob/CiRun/CiStepDurationRegressed (metrics rolled out 11-16, rules rewritten 11-18) at
    # "100% of the window", PosterProbeFailing (11-16) at 14.7/week from 5 episodes. A fraction of a two-day life is no
    # verdict on a rule; the owner (2026-11-18): rules newer than the snapshot are skipped and reported.
    def test_a_noisy_alert_watched_for_under_the_minimum_is_young_never_failed(self):
        self.assertEqual(bt.verdict(stats(1.0, 4, days=1.6), BUDGET, {}, [], True), ("young", None))

    def test_a_noisy_alert_watched_for_the_minimum_is_still_noisy(self):
        self.assertEqual(bt.verdict(stats(1.0, 4, days=7), BUDGET, {}, [], True)[0], "noisy")
        self.assertIsNotNone(bt.verdict(stats(1.0, 4, days=7), BUDGET, {}, [], True)[1])

    def test_a_young_rule_that_returned_nothing_over_a_missing_metric_is_still_dead(self):
        status, problem = bt.verdict(stats(0.0, 0, returned=False, days=1.6), BUDGET, {}, ["m"], True)
        self.assertEqual(status, "dead")
        self.assertIsNotNone(problem)

    def test_a_per_alert_budget_overrides_the_default(self):
        allow = {"max_firing_fraction": 0.2, "reason": "r"}
        self.assertEqual(bt.verdict(stats(0.1, 1), BUDGET, allow, [], True), ("ok", None))

    # Alert backtest #15 (run 44906327344): WorkerHttpHostCircuitOpen failed at 11.8% of 11-06..20 from 3 episodes,
    # most of it one host (bilety.pokis.pl, its certificate expired, down for days). For an alert whose firing is a
    # third party's own state, the length of a firing is the outage's, not the rule's: only the episode rate says
    # whether the rule misreads blips. #12 (run 44739915181, the six-hour hold) was that misreading: 15 episodes.
    def test_an_alert_judged_by_episodes_is_not_failed_for_a_long_firing(self):
        allow = {"judged_by": "episodes", "reason": "r"}
        self.assertEqual(bt.verdict(stats(0.118, 3), BUDGET, allow, [], True), ("ok", None))

    def test_an_alert_judged_by_episodes_still_fails_on_too_many_of_them(self):
        allow = {"judged_by": "episodes", "reason": "r"}
        status, problem = bt.verdict(stats(0.165, 15), BUDGET, allow, [], True)
        self.assertEqual(status, "noisy")
        self.assertIn("15 distinct times", problem)
        self.assertNotIn("of the window", problem)

    def test_an_unknown_judged_by_is_refused(self):
        status, problem = bt.verdict(stats(0.0, 0), BUDGET, {"judged_by": "episode", "reason": "r"}, [], True)
        self.assertEqual(status, "error")
        self.assertIn("'episode'", problem)

    def test_the_per_host_breaker_alert_is_judged_by_its_episodes(self):
        allow = (bt.load_yaml(FILES, bt.ALLOWLIST, {}).get("allow") or {}).get("WorkerHttpHostCircuitOpen") or {}
        self.assertEqual(bt.verdict(stats(0.118, 3), BUDGET, allow, [], True), ("ok", None))
        self.assertEqual(bt.verdict(stats(0.165, 15), BUDGET, allow, [], True)[0], "noisy")

    def test_no_data_over_a_missing_metric_is_dead(self):
        status, problem = bt.verdict(stats(returned=False), BUDGET, {}, ["gotk_reconcile_condition"],
                                     True)
        self.assertEqual(status, "dead")
        self.assertIn("gotk_reconcile_condition", problem)

    def test_no_data_over_present_metrics_is_merely_quiet(self):
        self.assertEqual(bt.verdict(stats(returned=False), BUDGET, {}, [], True), ("quiet", None))

    def test_an_undeployed_alert_is_not_called_dead(self):
        self.assertEqual(bt.verdict(stats(returned=False), BUDGET, {}, ["new_metric"], False),
                         ("not-deployed", None))

    def test_an_undeployed_absent_alert_over_metrics_with_no_series_is_not_deployed(self):
        # Alert backtest #94: LogRatesWatchStale's `absent(kinowo_log_rates_last_success_timestamp_seconds)` "fired" the
        # whole window, before the rule or the timer feeding its metric reached the fleet: the rule is newer than the data.
        reads = ["kinowo_log_rates_last_success_timestamp_seconds"]
        self.assertEqual(bt.verdict(stats(1.0, 1), BUDGET, {}, reads, False, reads), ("not-deployed", None))

    def test_an_undeployed_alert_firing_over_a_present_metric_is_still_judged(self):
        status, problem = bt.verdict(stats(1.0, 1), BUDGET, {}, ["new_metric"], False, ["new_metric", "up"])
        self.assertEqual(status, "noisy")
        self.assertIsNotNone(problem)

    def test_a_deployed_absent_alert_over_a_missing_metric_is_still_judged(self):
        self.assertEqual(bt.verdict(stats(1.0, 1), BUDGET, {}, ["m"], True, ["m"])[0], "noisy")

    def test_a_query_error_fails(self):
        status, problem = bt.verdict({"error": "boom", "returned_data": False}, BUDGET, {}, [], True)
        self.assertEqual(status, "error")


class GrafanaTranslation(unittest.TestCase):
    def rule(self, evaluator, no_data="OK"):
        return {"uid": "u", "condition": "C", "for": "5m", "noDataState": no_data, "data": [
            {"refId": "A", "model": {"expr": "min(up)", "instant": True}},
            {"refId": "C", "model": {"type": "threshold", "expression": "A",
                                     "conditions": [{"evaluator": evaluator}]}}]}

    def test_a_threshold_becomes_a_comparison(self):
        self.assertEqual(bt.grafana_as_prometheus(self.rule({"type": "gt", "params": [4]}), "f")["expr"],
                         "(min(up)) > 4.0")

    def test_no_data_alerting_also_fires_on_absence(self):
        rule = self.rule({"type": "lt", "params": [1]}, no_data="Alerting")
        self.assertEqual(bt.grafana_as_prometheus(rule, "f")["expr"],
                         "((min(up)) < 1.0) or absent(min(up))")

    def test_the_rules_are_read_through_files_by_suffix_and_a_missing_file_is_its_default(self):
        files = Files.in_memory()
        files.write_bytes("/r/a.rules", b"groups:\n- name: g\n  interval: 5m\n  rules:\n  - alert: A\n    expr: up == 0\n"
                                       b"  - record: r:x\n    expr: sum(up)\n")
        files.write_bytes("/r/notes.txt", b"groups:\n- name: g\n  rules:\n  - alert: Ignored\n    expr: up\n")
        self.assertEqual(["A"], sorted(bt.load_rules(files, "/r", None)))
        self.assertEqual({"r:x": {"expr": "sum(up)", "interval": "5m"}}, bt.load_recordings(files, "/r"))
        self.assertEqual({"d": 1}, bt.load_yaml(files, "/nope.yml", {"d": 1}))

    def test_every_rule_in_the_tree_loads(self):
        # A shape the translation refuses is a loud error here, not a silent skip at run time.
        alerts = bt.load_rules(FILES)
        self.assertTrue(any(a.get("grafana") for a in alerts.values()))
        self.assertIn("MongodNoPrimary", alerts)
        self.assertEqual("5m", alerts["CityDarkInBothTiers"]["interval"])


class EvaluationStep(unittest.TestCase):
    class Recorder(object):
        def __init__(self):
            self.steps = []

        def presence(self, expr, start, end, step):
            self.steps.append(step)
            return {}

    def test_a_rule_is_asked_once_per_group_interval_not_more_often(self):
        prom = self.Recorder()
        bt.backtest(prom, {"expr": "x", "interval": "5m"}, 3600, 7200, 60, bt.History())
        bt.backtest(prom, {"expr": "x", "interval": "30s"}, 3600, 7200, 60, bt.History())
        bt.backtest(prom, {"expr": "x"}, 3600, 7200, 60, bt.History())
        self.assertEqual([300, 60, 60], prom.steps)


class RecordingRuleExpansion(unittest.TestCase):
    """An alert over a recording rule reads what Prometheus RECORDED, i.e. the deployed rule. A
    recording changed in this tree is backtested as written by substituting its expression."""

    RECORDS = {
        "ci:x:baseline": {"expr": "quantile_over_time(0.5, x[7d] offset 2d)", "interval": "5m"},
        "ci:x:threshold": {"expr": "ci:x:baseline * 1.4", "interval": "5m"},
        "ci:x:recent": {"expr": "quantile_over_time(0.5, x[2d])", "interval": "5m"},
    }

    def test_a_changed_recording_is_inlined_and_an_unchanged_one_is_read(self):
        out = bt.expand_recordings("ci:x:recent > ci:x:threshold", self.RECORDS, {"ci:x:recent"})
        self.assertEqual(out, "(quantile_over_time(0.5, x[2d])) > ci:x:threshold")

    def test_a_recording_over_a_changed_one_is_stale_too(self):
        stale = bt.stale_recordings(self.RECORDS, {"ci:x:baseline": "changed", "ci:x:threshold": "same",
                                                   "ci:x:recent": "same"},
                                    lambda name, expr: "same" if name != "ci:x:baseline" else expr)
        self.assertEqual(stale, {"ci:x:baseline", "ci:x:threshold"})

    def test_a_recording_prometheus_has_not_loaded_is_stale(self):
        stale = bt.stale_recordings(self.RECORDS, {"ci:x:recent": "same", "ci:x:threshold": "same"},
                                    lambda name, expr: "same")
        self.assertEqual(stale, {"ci:x:baseline", "ci:x:threshold"})

    def test_a_loaded_recording_with_no_series_in_the_window_is_stale(self):
        # Loaded now but recorded nothing in the window (deployed after the copy ends, 2026-11-18:
        # country_city:worker_movies_served:min2h read as DEAD over a copy ending at midnight): what it
        # would have recorded is its expression, so it is inlined rather than read as absent.
        loaded = {name: "same" for name in self.RECORDS}
        stale = bt.stale_recordings(self.RECORDS, loaded, lambda name, expr: "same",
                                    recorded={"ci:x:baseline", "ci:x:threshold"})
        self.assertEqual(stale, {"ci:x:recent"})

    def test_a_recording_redeployed_in_the_window_is_stale_though_loaded_as_written(self):
        # Alert backtest #57: the poster beacon floor went 3 -> 20 on 11-25; Prometheus had the new rule loaded, so
        # its series before the deploy -- recorded under the old floor -- were read as the tree's rule.
        loaded = {name: "same" for name in self.RECORDS}
        stale = bt.stale_recordings(self.RECORDS, loaded, lambda name, expr: "same", redeployed={"ci:x:baseline"})
        self.assertEqual(stale, {"ci:x:baseline", "ci:x:threshold"})

    def test_only_a_redeploy_after_the_window_starts_counts(self):
        import backtest_run
        redeployed = {"a": {"deployed": "2026-11-25T07:05:00Z"}, "b": {"deployed": "2026-11-10T00:00:00Z"}}
        start = bt.parse_time("2026-11-21T20:00:00Z")
        self.assertEqual(backtest_run.redeployed_in_window(redeployed, start), {"a"})
        self.assertEqual(backtest_run.redeployed_in_window(redeployed, bt.parse_time("2026-11-26T00:00:00Z")), set())

    def test_nested_recordings_expand_all_the_way_down(self):
        out = bt.expand_recordings("ci:x:threshold", self.RECORDS, {"ci:x:baseline", "ci:x:threshold"})
        self.assertEqual(out, "((quantile_over_time(0.5, x[7d] offset 2d)) * 1.4)")

    def test_an_offset_reads_the_recording_as_it_was_then_through_a_subquery(self):
        out = bt.expand_recordings("ci:x:recent offset 1d > 3", self.RECORDS, {"ci:x:recent"})
        self.assertEqual(out, "last_over_time((quantile_over_time(0.5, x[2d]))[5m:5m] offset 1d) > 3")

    def test_a_range_over_a_recording_reads_what_it_would_have_recorded_through_a_subquery(self):
        out = bt.expand_recordings("max_over_time(ci:x:recent[21h55m] offset 10m) >= 4", self.RECORDS,
                                   {"ci:x:recent"})
        self.assertEqual(out, "max_over_time((quantile_over_time(0.5, x[2d]))[21h55m:5m] offset 10m) >= 4")
        out = bt.expand_recordings("min_over_time(ci:x:recent[1h])", self.RECORDS, {"ci:x:recent"})
        self.assertEqual(out, "min_over_time((quantile_over_time(0.5, x[2d]))[1h:5m])")

    def test_a_name_inside_a_longer_name_or_a_string_is_left_alone(self):
        records = {"ci:x": {"expr": "up", "interval": "1m"}}
        self.assertEqual(bt.expand_recordings('ci:x:other + ci:xy{a="ci:x"}', records, {"ci:x"}),
                         'ci:x:other + ci:xy{a="ci:x"}')

    def test_matchers_on_a_changed_recording_are_refused(self):
        with self.assertRaises(ValueError):
            bt.expand_recordings('ci:x:recent{window="2d"}', self.RECORDS, {"ci:x:recent"})

    def test_the_tree_s_recordings_load_with_their_group_interval(self):
        records = bt.load_recordings(FILES)
        self.assertEqual(records["ci:job_seconds:baseline"]["interval"], "5m")


class ChunkSplitting(unittest.TestCase):
    """A query_range chunk Prometheus cannot evaluate inside its query timeout is halved and both
    halves asked again, down to a floor -- not retried whole (which times out the same way) and
    not dropped as an `error` row, which is how ten heavy rules sat in the 2026-11-18 baseline."""

    STEP = 60

    def fake(self, max_span, calls):
        """A query_range that times out on any span over `max_span` seconds, else returns one
        sample per step of one series."""
        def get_chunk(start, end):
            calls.append((start, end))
            if end - start > max_span:
                raise bt.QueryTimeout("query timed out in expression evaluation")
            return [{"metric": {"a": "1"}, "values": [[t, "1"] for t in range(start, end + 1, self.STEP)]}]
        return get_chunk

    def test_a_chunk_that_times_out_is_halved_until_it_answers_and_nothing_is_lost(self):
        calls = []
        day = 86400
        series = bt.fetch_range(self.fake(day // 4, calls), 0, day - self.STEP, self.STEP, chunk=day, min_chunk=3600)
        self.assertEqual(series['{"a": "1"}'], set(range(0, day, self.STEP)))
        self.assertEqual(calls[0], (0, day - self.STEP))             # the whole day first
        answered = [c for c in calls if c[1] - c[0] <= day // 4]
        self.assertEqual(len(answered), 4)                            # then four quarters
        self.assertEqual(sorted(answered)[0][0], 0)
        self.assertEqual(sorted(answered)[-1][1], day - self.STEP)

    def test_split_points_stay_on_the_step_grid(self):
        calls = []
        bt.fetch_range(self.fake(7 * 3600, calls), 0, 86400 - self.STEP, self.STEP, chunk=86400, min_chunk=3600)
        for start, end in calls:
            self.assertEqual(start % self.STEP, 0)
            self.assertEqual(end % self.STEP, 0)

    def test_a_chunk_still_timing_out_at_the_floor_raises(self):
        with self.assertRaises(bt.QueryTimeout):
            bt.fetch_range(self.fake(60, []), 0, 86400 - self.STEP, self.STEP, chunk=86400, min_chunk=3600)

    def test_a_query_that_answers_is_asked_once_per_chunk(self):
        calls = []
        bt.fetch_range(self.fake(10 ** 9, calls), 0, 2 * 86400 - self.STEP, self.STEP, chunk=86400, min_chunk=3600)
        self.assertEqual(calls, [(0, 86400 - self.STEP), (86400, 2 * 86400 - self.STEP)])

    def test_timeouts_are_told_apart_from_other_errors(self):
        for message in ("query timed out in expression evaluation", "expanding series: context deadline exceeded",
                        "curl: (28) Operation timed out after 180002 milliseconds with 0 bytes received"):
            self.assertTrue(bt.is_query_timeout(message), message)
        for message in ("curl: (97) connection to proxy closed", "parse error at char 3", "exceeded maximum resolution"):
            self.assertFalse(bt.is_query_timeout(message), message)


RULES_DOCUMENT = {"status": "success", "data": {"groups": [
    {"name": "a", "rules": [
        {"type": "alerting", "name": "HostDown", "query": "up == 0"},
        {"type": "recording", "name": "job:up:sum", "query": "sum by (job) (up)"}]},
    {"name": "b", "rules": [{"type": "alerting", "name": "DiskFull", "query": "disk > 0.9"}]}]}}


def write_snapshot(directory, version="3.12.0", blocks=()):
    """`blocks`: each block's (minTime, maxTime) in seconds; its meta.json is all that is written of it."""
    os.makedirs(os.path.join(directory, "tsdb"))
    for index, (start, end) in enumerate(blocks):
        os.makedirs(os.path.join(directory, "tsdb", "B%d" % index))
        with open(os.path.join(directory, "tsdb", "B%d" % index, "meta.json"), "w") as handle:
            json.dump({"minTime": int(start * 1000), "maxTime": int(end * 1000)}, handle)
    for name, body in (("rules.json", RULES_DOCUMENT),
                       ("buildinfo.json", {"status": "success", "data": {"version": version}}),
                       ("pull.json", {"pulled_at": 1795000000, "blocks": ["B%d" % index for index in range(len(blocks))],
                                      "min_time": 1793700000.0, "max_time": 1794990000.0})):
        with open(os.path.join(directory, name), "w") as handle:
            json.dump(body, handle)


class SnapshotSource(unittest.TestCase):
    """--source snapshot reads what PRODUCTION had loaded, and the window its copy covers -- never the
    replay's own rules (it loads none) or the wall clock."""

    def setUp(self):
        self.work = tempfile.mkdtemp()
        write_snapshot(self.work)
        self.snapshot = bt.Snapshot(self.work, FILES)

    def tearDown(self):
        shutil.rmtree(self.work)

    def test_loaded_rules_are_the_captured_ones(self):
        self.assertEqual(self.snapshot.loaded_alerts(), {"HostDown", "DiskFull"})
        self.assertEqual(self.snapshot.loaded_recordings(), {"job:up:sum": "sum by (job) (up)"})

    def test_the_window_is_the_copy_s_range(self):
        self.assertEqual((self.snapshot.history().floor, self.snapshot.latest()), (1793700000.0, 1794990000.0))
        self.assertEqual(self.snapshot.version, "3.12.0")

    def test_the_replay_never_rewrites_or_retires_a_copied_block(self):
        arguments = bt.replay_arguments("prometheus", "/c.yml", "/data", 9999, 16)
        self.assertIn("--storage.tsdb.min-block-duration=2h", arguments)
        self.assertIn("--storage.tsdb.max-block-duration=2h", arguments)
        self.assertIn("--storage.tsdb.retention.time=3650d", arguments)
        self.assertIn("--web.listen-address=127.0.0.1:9999", arguments)
        self.assertIn("--query.max-concurrency=16", arguments)


class MissingHistory(unittest.TestCase):
    """Alert backtest #101 (run 49732079750): the snapshot lacked the block of 12-15 00:00Z..18:00Z, so 24 absent-style
    alerts "fired" for 5% of the window. A stretch no block covers is no history: nothing is judged over it."""

    HOUR = 3600
    WINDOW = (0, 48 * 3600)
    GAP = (20 * 3600, 38 * 3600)

    class Series(object):
        """A Prometheus answering one series at every step of [start, end] that `returned` holds."""

        def __init__(self, returned):
            self.returned = returned

        def presence(self, expr, start, end, step, chunk=86400):
            return {"{}": {t for t in bt.grid_of(start, end, step) if self.returned(t)}}

    def fired(self, returned, history):
        return bt.backtest(self.Series(returned), {"expr": "absent(x)", "for": "10m"}, *self.WINDOW, 60, history,
                           lead_in=False)

    def in_gap(self, t):
        # absent() turns true one lookback into the hole and clears at the first scrape after it
        return self.GAP[0] + 300 < t <= self.GAP[1] + 60

    def test_a_snapshot_names_the_stretch_no_block_covers(self):
        work = tempfile.mkdtemp()
        try:
            hour = self.HOUR
            write_snapshot(work, blocks=[(38 * hour, 48 * hour), (0, 12 * hour), (12 * hour + 4, 20 * hour),
                                         (2 * hour, 4 * hour)])
            self.assertEqual([self.GAP], bt.Snapshot(work, FILES).history().missing)
        finally:
            shutil.rmtree(work)

    def test_an_absent_alert_is_not_blamed_for_it(self):
        blamed = self.fired(self.in_gap, bt.History())
        self.assertGreater(blamed["firing_fraction"], 0.3)
        judged = self.fired(self.in_gap, bt.History(missing=[self.GAP]))
        self.assertEqual((0.0, 0, False), (judged["firing_fraction"], judged["episodes"], judged["returned_data"]))
        self.assertEqual(30 / 24.0, judged["days"])

    def test_an_alert_firing_outside_it_is_judged_over_the_hours_that_exist(self):
        stats = self.fired(lambda t: t > 45 * self.HOUR, bt.History(missing=[self.GAP]))
        self.assertAlmostEqual(stats["firing_fraction"], (3 - 1 / 6.0) / 30, places=2)
        self.assertEqual(1, stats["episodes"])

    def test_production_s_own_firing_is_measured_over_the_same_hours(self):
        observed = bt.observed_fraction(self.Series(lambda t: t < self.GAP[0]), "A", *self.WINDOW, 60,
                                        bt.History(missing=[self.GAP]))
        self.assertAlmostEqual(observed, 20 / 30.0, places=2)

    def test_a_metric_rolled_out_before_it_is_still_a_rollout(self):
        present = self.Series(lambda t: t >= 10 * self.HOUR and not self.in_gap(t))
        self.assertEqual({}, bt.metric_rollouts(present, {"x"}, *self.WINDOW, 1, bt.History()))
        self.assertEqual({"x": 10 * self.HOUR},
                         bt.metric_rollouts(present, {"x"}, *self.WINDOW, 1, bt.History(missing=[self.GAP])))

    def test_an_incident_reaching_into_it_is_contradicted_only_by_what_fired(self):
        catalogue = [{"id": "i", "start": "1970-01-01T19:00:00Z", "end": "1970-01-01T21:00:00Z",
                      "expect_firing": ["A"]}]
        alerts = {"A": {"expr": "x", "for": "0s"}}

        def problems(history):
            return bt.check_incidents(self.Series(lambda t: False), alerts, catalogue, 60, history, None, self.WINDOW[1])[1]
        self.assertEqual(1, len(problems(bt.History())))
        self.assertEqual([], problems(bt.History(missing=[self.GAP])))


class AlertSelection(unittest.TestCase):
    """--alert, --group and --from-log: a union, so a fixer can replay only what a red named."""
    ALERTS = {
        "IdentityIncrementalDrift": {"file": "identity-regressions.rules"},
        "IdentityOther": {"file": "identity-regressions.rules"},
        "HostDown": {"file": "hosts.rules"},
        "DiskFull": {"file": "hosts.rules"},
    }
    LOG = "\n".join([
        "backtesting 224 alerts",
        "2026-11-19T12:50:01.123Z FAILED -- 3 problem(s):",
        "  - IdentityIncrementalDrift (identity-regressions.rules): fired 86.9% of the window",
        "  - incident 2026-11-01-outage: HostDown should have fired between a and b and did not",
        "  - incident 2026-11-02-x names Retired, which no rule defines",
        "  - conditional_metrics: kinowo_x has no series",
    ])

    def test_no_flag_selects_nothing_in_particular(self):
        self.assertIsNone(bt.select_alerts(self.ALERTS))

    def test_a_group_selects_the_alerts_of_that_rule_file(self):
        self.assertEqual(bt.select_alerts(self.ALERTS, groups=["hosts.rules"]), ["DiskFull", "HostDown"])

    def test_the_log_names_the_alerts_in_rule_and_incident_problems_only(self):
        self.assertEqual(bt.alerts_named_in_log(self.LOG, self.ALERTS), {"IdentityIncrementalDrift", "HostDown"})

    def test_the_flags_combine_as_a_union(self):
        self.assertEqual(bt.select_alerts(self.ALERTS, names=["DiskFull"], groups=["identity-regressions.rules"],
                                          log_text=self.LOG),
                         ["DiskFull", "HostDown", "IdentityIncrementalDrift", "IdentityOther"])

    def test_a_log_naming_no_alert_selects_all(self):
        self.assertEqual(bt.select_alerts(self.ALERTS, log_text="  - conditional_metrics: x\n"), sorted(self.ALERTS))

    def test_an_unknown_alert_or_rule_file_is_refused_by_name(self):
        self.assertEqual(bt.unknown_selection(["Nope", "Also"], [], self.ALERTS), "unknown alert(s): Also, Nope")
        self.assertEqual(bt.unknown_selection(["HostDown"], ["b.rules"], self.ALERTS), "unknown rule file(s): b.rules")
        self.assertIsNone(bt.unknown_selection(["HostDown"], ["hosts.rules"], self.ALERTS))

    def test_a_group_no_alert_belongs_to_selects_nothing(self):
        self.assertEqual(bt.select_alerts(self.ALERTS, groups=["b.rules"]), [])


class UnreachableRunner(RecordingRunner):
    """curl finds nothing listening: every command fails with curl's connection refusal."""

    def captured(self, command):
        return Captured(7, "", "curl: (7) Failed to connect")


class SourceSwitch(unittest.TestCase):
    def run_tool(self, *argv):
        runner = UnreachableRunner()
        code = bt.run(list(argv), {}, ManualClock(), 0.0, runner, Files.in_memory())
        return code, runner.commands

    def test_the_default_is_the_snapshot_and_it_never_asks_production(self):
        missing = os.path.join(tempfile.gettempdir(), "no-such-backtest-snapshot")
        code, commands = self.run_tool("--snapshot", missing)
        self.assertEqual((code, commands), (2, []))

    def test_live_asks_production_through_the_tunnel(self):
        code, commands = self.run_tool("--source", "live", "--prometheus", "http://p:9090", "--socks", "s:1")
        self.assertEqual(code, 2)
        self.assertEqual([list(c.argv) for c in commands],
                         [["curl", "--socks5-hostname", "s:1", "-s", "--max-time", "5", "http://p:9090/-/ready"]])

    def test_the_environment_gives_the_flags_their_defaults_and_curl_its_environment(self):
        runner = UnreachableRunner()
        env = {"BACKTEST_PROMETHEUS": "http://env:9090", "BACKTEST_SOCKS": "", "PROXY": "x"}
        bt.run(["--source", "live"], env, ManualClock(), 0.0, runner, Files.in_memory())
        self.assertEqual([(list(c.argv), dict(c.env)) for c in runner.commands],
                         [(["curl", "-s", "--max-time", "5", "http://env:9090/-/ready"], env)])


class PrometheusOverCurl(unittest.TestCase):
    """The HTTP API over an injected runner and clock: what is asked, how a failure is retried and waited for."""

    def prom(self, *answers):
        queue = list(answers)

        class Scripted(RecordingRunner):
            def captured(self, command):
                return queue.pop(0)
        self.runner, self.clock = Scripted(), ManualClock()
        return bt.Prometheus("http://p:9090/", "s:1", self.clock, self.runner, {"K": "v"})

    def test_a_success_is_asked_once_with_the_query_encoded(self):
        prom = self.prom(Captured(0, '{"status": "success", "data": {"x": 1}}', ""))
        self.assertEqual(prom.get("/api/v1/query", {"query": "up == 0"}), {"x": 1})
        (command,) = self.runner.commands
        self.assertEqual(list(command.argv), ["curl", "-sS", "-G", "--max-time", "660", "--data", "query=up+%3D%3D+0",
                                              "--socks5-hostname", "s:1", "http://p:9090/api/v1/query"])
        self.assertEqual(dict(command.env), {"K": "v"})
        self.assertEqual(self.clock.slept, [])

    def test_a_failed_reply_is_asked_again_after_a_growing_wait(self):
        prom = self.prom(Captured(56, "", "curl: (56) reset"), Captured(0, '{"status": "error", "error": "busy"}', ""),
                         Captured(0, '{"status": "success", "data": 7}', ""))
        self.assertEqual(prom.get("/p", {}), 7)
        self.assertEqual(self.clock.slept, [2, 4])

    def test_three_failures_raise_the_last_error(self):
        prom = self.prom(*[Captured(56, "", "curl: (56) reset")] * 3)
        with self.assertRaisesRegex(RuntimeError, "reset"):
            prom.get("/p", {})
        self.assertEqual(self.clock.slept, [2, 4, 6])

    def test_a_timeout_is_not_waited_for_but_raised_for_the_caller_to_split(self):
        prom = self.prom(Captured(28, "", "curl: (28) Operation timed out"))
        with self.assertRaises(bt.QueryTimeout):
            prom.get("/p", {})
        self.assertEqual(self.clock.slept, [])

    def test_ready_is_curl_s_exit_status(self):
        self.assertTrue(self.prom(Captured(0, "", "")).ready())
        self.assertFalse(self.prom(Captured(7, "", "")).ready())


class RunFiles(unittest.TestCase):
    """The run's own files go through the Files it is handed."""

    def test_a_failing_run_s_log_is_read_leniently_for_the_alerts_it_names(self):
        files = Files.in_memory()
        files.write_bytes("/logs/red.log", b"  - HostDown (hosts.rules): fired\n\xff")
        args = argparse.Namespace(alert=[], group=[], from_log="/logs/red.log")
        selected, refusal = sys.modules["backtest_run"]._selection(args, {"HostDown": {"file": "hosts.rules"}, "Other": {"file": "o.rules"}}, files)
        self.assertEqual((selected, refusal), (["HostDown"], None))

    def test_the_baseline_is_written_sorted_and_newline_terminated(self):
        files = Files.in_memory()
        sys.modules["backtest_run"]._write_baseline({"b": 1, "a": [2]}, files)
        self.assertEqual(files.read_text(sys.modules["backtest_run"].BASELINE), '{\n  "a": [\n    2\n  ],\n  "b": 1\n}\n')


DAY = 86400.0
NOW = 1795000000.0


class FakeSource(object):
    """A source whose history ends `behind` days before NOW; its rules are never read by these cases."""

    def __init__(self, behind):
        self.end = NOW - behind * DAY

    def latest(self):
        return self.end

    def history(self):
        return bt.History(self.end - 15 * DAY)


class Freshness(unittest.TestCase):
    """What a snapshot's age does to a run: nothing, a warning, or the tool's error (exit 2)."""

    def run_it(self, behind, **args):
        out = io.StringIO()
        namespace = argparse.Namespace(**{"days": 14, "end": None, "alert": ["NoSuchAlert"], "group": [],
                                          "from_log": None, **args})
        with contextlib.redirect_stdout(out):
            try:
                code = bt.run_backtest(namespace, None, FakeSource(behind), Files.in_memory(), ManualClock(), NOW)
            except Exception as err:  # past the freshness check the run needs a Prometheus: it got none
                code = type(err).__name__
        return code, out.getvalue()

    def test_a_fresh_snapshot_says_nothing(self):
        self.assertEqual(bt.freshness(NOW - DAY, NOW, 14), (None, None))

    def test_a_snapshot_older_than_two_days_warns_and_the_run_goes_on(self):
        code, out = self.run_it(5)
        self.assertIn("WARNING -- the snapshot ends", out)
        self.assertNotEqual(code, 2 if "TOOL ERROR" in out else None)
        self.assertNotIn("cannot cover", out)

    def test_a_snapshot_that_ends_before_the_window_starts_is_the_tool_s_error(self):
        code, out = self.run_it(20)
        self.assertEqual(code, 2)
        self.assertIn("TOOL ERROR -- the snapshot ends", out)
        self.assertIn("cannot cover the last 14 days", out)

    def test_an_explicit_end_is_a_replay_of_the_past_and_never_stale(self):
        code, out = self.run_it(20, end="2026-11-20T00:00:00Z")
        self.assertNotIn("cannot cover", out)
        self.assertNotIn("WARNING", out)


class ACrashIsTheToolsError(unittest.TestCase):
    def test_an_unexpected_exception_exits_2_with_its_summary(self):
        real = bt._replayed
        bt._replayed = lambda args, files, clock, now, connect: (_ for _ in ()).throw(ModuleNotFoundError("No module named 'processes'"))
        out, err = io.StringIO(), io.StringIO()
        try:
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                code = bt.run([], {}, ManualClock(), 0.0, RecordingRunner(), Files.in_memory())
        finally:
            bt._replayed = real
        self.assertEqual(code, 2)
        self.assertIn("TOOL ERROR -- ModuleNotFoundError: No module named 'processes'", out.getvalue())
        self.assertIn("Traceback", err.getvalue())

    def test_a_verdict_over_budget_is_still_1(self):
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            self.assertEqual(sys.modules["backtest_run"]._failure(["HostDown: fired 90% of the window"]), 1)
        self.assertIn("FAILED -- 1 problem(s)", out.getvalue())


class MetricNamesFromTheSnapshot(unittest.TestCase):
    """Alert backtest #5/#6: five conditional_metrics entries outlived their deploys, and striking one needs
    metric-names.json to hold its metric -- written only by snapshot-label-values from production's Prometheus. The
    snapshot the backtest replays is a copy of that history: the backtest writes the same file from it."""

    def test_the_names_the_window_holds_are_written_as_snapshot_label_values_writes_them(self):
        work = tempfile.mkdtemp()
        try:
            out = os.path.join(work, "metric-names.json")
            end = bt.parse_time("2026-11-19T00:00:00Z")
            bt.refresh_metric_names({"coredns_dns_responses_total", "up", "no_rule_reads_this_metric"}, 14, end, FILES, out)
            with open(out) as f:
                written = json.load(f)
            self.assertEqual((written["taken"], written["window_days"]), ("2026-11-19", 14))
            self.assertIn("coredns_dns_responses_total", written["names"])
            self.assertNotIn("no_rule_reads_this_metric", written["names"])
        finally:
            shutil.rmtree(work)


class IncidentsEndWithTheHistory(unittest.TestCase):
    def test_an_incident_window_is_clipped_to_the_end_of_the_history_not_the_wall_clock(self):
        asked = []

        class Recording(object):
            def presence(self, expr, start, end, step, chunk=86400):
                asked.append(end)
                return {}
        catalogue = [{"id": "i", "start": "2026-11-01T00:00:00Z", "end": "2026-11-30T00:00:00Z",
                      "expect_quiet": ["A"]}]
        end = bt.parse_time("2026-11-10T00:00:00Z")
        bt.check_incidents(Recording(), {"A": {"expr": "x", "for": "0s"}}, catalogue, 60, bt.History(), None, end)
        self.assertEqual(asked, [end - 60])

    def test_an_incident_the_history_ends_inside_is_not_contradicted_by_an_alert_still_silent(self):
        # Alert backtest #134: a reboot owed from 12-21 14:27Z to 12-23, its history ending 12-22 12:00Z, before the
        # day-long hold of AutoApplyBlocked had passed. Once the history holds the whole incident, silence is judged.
        class Silent(object):
            def presence(self, expr, start, end, step, chunk=86400):
                return {}
        catalogue = [{"id": "i", "start": "2026-11-01T00:00:00Z", "end": "2026-11-03T00:00:00Z", "grace": "10m",
                      "expect_firing": ["A"]}]

        def problems(end):
            return bt.check_incidents(Silent(), {"A": {"expr": "x", "for": "1d"}}, catalogue, 60, bt.History(), None,
                                      bt.parse_time(end))[1]
        self.assertEqual(problems("2026-11-01T12:00:00Z"), [])
        self.assertEqual(problems("2026-11-04T00:00:00Z"), [
            "incident i: A should have fired between 2026-11-01T00:00:00Z and 2026-11-03T00:10:00Z and did not"])

    def test_an_incident_before_the_retained_history_is_skipped_and_reported_not_failed(self):
        # Alert backtest #1 (run 44404703989): 29 September incidents of the catalogue start before the
        # snapshot's retention, and each failed the run, so the check could never stay green as incidents age.
        # The owner (2026-11-18): skip and report them, never prune the catalogue.
        asked = []

        class Recording(object):
            def presence(self, expr, start, end, step, chunk=86400):
                asked.append(start)
                return {}
        catalogue = [{"id": "old", "start": "2026-09-01T00:00:00Z", "end": "2026-09-02T00:00:00Z",
                      "expect_firing": ["A"]}]
        floor, end = bt.parse_time("2026-10-30T06:00:00Z"), bt.parse_time("2026-11-18T00:00:00Z")
        results, problems = bt.check_incidents(Recording(), {"A": {"expr": "x", "for": "0s"}}, catalogue, 60,
                                               bt.History(floor), None, end)
        self.assertEqual(problems, [])
        self.assertEqual(results, [{"id": "old", "skipped": "starts before retention (2026-10-30T06:00:00Z)"}])
        self.assertEqual(asked, [])


@unittest.skipUnless(os.environ.get("BACKTEST_PROMETHEUS_BINARY"),
                     "set BACKTEST_PROMETHEUS_BINARY to a Prometheus to start a real replay")
class RealReplay(unittest.TestCase):
    """The replay against a real Prometheus binary: it starts over a private copy, refuses another
    version than production's, and leaves nothing behind."""

    def setUp(self):
        self.work = tempfile.mkdtemp()
        self.binary = os.environ["BACKTEST_PROMETHEUS_BINARY"]
        self.version = subprocess.run([self.binary, "--version"], capture_output=True, text=True) \
            .stdout.split()[2]

    def tearDown(self):
        shutil.rmtree(self.work)

    @staticmethod
    def effects():
        clock, runner = SystemClock(), SubprocessRunner()
        return clock, lambda url: bt.Prometheus(url, None, clock, runner, os.environ)

    def test_it_answers_and_tears_down(self):
        write_snapshot(self.work, self.version)
        replay = bt.Replay(bt.Snapshot(self.work, FILES), self.binary, 4, FILES, *self.effects())
        with replay as prom:
            self.assertTrue(prom.ready())
        self.assertIsNotNone(replay.process.poll())
        self.assertFalse(os.path.exists(replay.work))
        self.assertEqual(os.listdir(os.path.join(self.work, "tsdb")), [], "the snapshot was written to")

    def test_another_version_than_production_s_is_refused(self):
        write_snapshot(self.work, "2.0.0")
        with self.assertRaises(RuntimeError):
            with bt.Replay(bt.Snapshot(self.work, FILES), self.binary, 4, FILES, *self.effects()):
                pass


class EveryQueryRangeIsATask(unittest.TestCase):
    """Alert backtest #124-#132: two alerts reading `[7d]` of a recording cost 1336 s and 1366 s of a 1500 s run, because
    an alert's fourteen day-long ranges ran back to back on ONE pool worker while the others idled; past an hour once
    the runner was busy. Every range of every alert is a task of the one pool."""

    DAY = 86400
    WINDOW = (0, 4 * 86400, 60, bt.History())

    class Fleet(object):
        """A Prometheus answering one series at every step of each range, recording the ranges it was asked and, when
        `meet` is given, holding each asking until that many are in flight at once."""

        def __init__(self, meet=0, failing=None):
            self.clock = ManualClock()
            self.asked = []
            self.failing = failing
            self.barrier = threading.Barrier(meet, timeout=20) if meet else None

        def presence_of_range(self, expr, first, last, step):
            self.asked.append((expr, first, last))
            if self.barrier:
                self.barrier.wait()
            if expr == self.failing:
                raise RuntimeError("parse error")
            return {"{}": {t for t in bt.grid_of(first, last, step) if t % 600 == 0}}

    def runs(self, fleet, rollouts=None):
        run = sys.modules["backtest_run"]
        alerts = {"A": {"expr": "a", "for": "10m"}, "B": {"expr": "b", "for": "0s"}}
        return run.AlertRuns(fleet, alerts, run.Window(*self.WINDOW), rollouts or {}, {"A": set(), "B": set()}, {}, {})

    def test_an_alert_s_ranges_are_asked_together_not_one_after_another(self):
        fleet = self.Fleet(meet=5)  # B's five ranges (four days and the window's last step): a serial alert would wait for a barrier no one else reaches
        results = self.runs(fleet).run_all(["B"], 4)
        self.assertEqual(["B"], list(results))
        self.assertEqual(10, len(fleet.asked))  # five ranges of its own expression and five of its ALERTS

    def test_the_results_are_what_asking_each_alert_whole_gives(self):
        fleet = self.Fleet()
        results = self.runs(fleet).run_all(["A", "B"], 4)
        window = bt.History()
        for name, rule in (("A", {"expr": "a", "for": "10m"}), ("B", {"expr": "b", "for": "0s"})):
            serial = bt.backtest(self.Whole(), rule, 0, 4 * self.DAY, 60, window)
            self.assertEqual(serial, {k: v for k, v in results[name].stats.items() if k in serial})
            self.assertEqual(bt.observed_fraction(self.Whole(), name, 0, 4 * self.DAY, 60, window), results[name].observed)

    class Whole(object):
        def presence(self, expr, start, end, step, chunk=86400):
            return {"{}": {t for t in bt.grid_of(start, end, step) if t % 600 == 0}}

    def test_a_range_that_fails_is_its_alert_s_error_and_no_other_s(self):
        results = self.runs(self.Fleet(failing="a")).run_all(["A", "B"], 4)
        self.assertEqual(({"error": "parse error", "returned_data": False}, None), (results["A"].stats, results["A"].observed))
        self.assertTrue(results["B"].stats["returned_data"])

    def test_an_alert_is_clipped_to_the_rollout_of_what_it_reads(self):
        run = sys.modules["backtest_run"]
        runs = run.AlertRuns(self.Fleet(), {"A": {"expr": "a", "for": "0s"}}, run.Window(*self.WINDOW), {"m": 2 * self.DAY},
                             {"A": {"m"}}, {}, {})
        result = runs.run_all(["A"], 2)["A"]
        self.assertEqual(2 * self.DAY, result.clipped)

    def test_the_slowest_alerts_are_named_by_their_query_time(self):
        run = sys.modules["backtest_run"]
        results = {n: run.Result(0, {}, None, secs) for n, secs in (("a", 5.0), ("b", 90.0), ("c", 20.0))}
        self.assertEqual(["      90 s  b", "      20 s  c"],
                         run.slowest(["a", "b", "c"], results, count=2))


class CurlOutwaitsPrometheus(unittest.TestCase):
    def test_curl_waits_past_the_replay_s_own_query_timeout(self):
        timeout = [a for a in bt.replay_arguments("p", "c", "d", 1, 4) if a.startswith("--query.timeout=")]
        self.assertEqual(["--query.timeout=10m"], timeout)
        self.assertGreater(sys.modules["backtest_prometheus"].REQUEST_SECONDS, 10 * 60)


class ArePresenceRangesCut(unittest.TestCase):
    def test_a_window_is_cut_into_day_long_ranges_on_the_step_grid(self):
        self.assertEqual([(0, 86340), (86400, 129540)], bt.chunk_ranges(0, 129540, 60))

    def test_the_series_of_several_ranges_are_one(self):
        merged = sys.modules["backtest_prometheus"].merged_series([{"a": {1}}, {"a": {2}, "b": {3}}])
        self.assertEqual({"a": {1, 2}, "b": {3}}, merged)


if __name__ == "__main__":
    unittest.main(verbosity=2)
