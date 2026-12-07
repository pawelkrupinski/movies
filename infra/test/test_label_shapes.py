#!/usr/bin/env python3
"""Every label matcher in every alert rule and dashboard panel, checked against the label values
the fleet ACTUALLY produces.

WHY. A matcher that misses is not an error anywhere: Prometheus answers a smaller result, the
alert watches less than its name says, and the panel draws a plausible line over part of the
fleet. promtool cannot see it either, because a test's input series are typed by the same person
with the same wrong idea of what the labels look like. Two of these shipped in one day:

- `UserStateWritesFailing` matched `route=~"/api/me.*"`. Play's `route` label carries the mount
  prefix, so the four mounted countries report `/uk/api/me/state` and the alert (and its panel)
  only ever saw Poland.
- `CinemaScrapeFailureShareHigh` excluded the per-venue enrichment rows (`Kino Muza|enrichment`)
  but not the chain-wide ones (`Cineworld Enrichment`), and one failing chain detail endpoint
  outweighed every venue scrape in the UK: its three-day "scrape failure" spike was enrichment.

Both are the same shape of mistake: the pattern treats two values that MEAN the same thing
differently. So beyond "does this pattern name any real value", the check below groups real values
into shapes that must be treated alike -- a route with and without its country mount, an
enrichment row whichever separator names it -- and fails a matcher that splits a group.

The values come from infra/test/label-values.json, a snapshot of the fleet Prometheus written by
infra/bin/snapshot-label-values. A matcher on a (metric, label) the snapshot has not seen fails
with the instruction to re-run it.

Run: python3 infra/test/test_label_shapes.py   (also run by test_alert_rules.sh)
"""

import json
import os
import re
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import app_metrics_catalogue  # noqa: E402
import promql_selectors  # noqa: E402

SNAPSHOT = os.path.join(HERE, "label-values.json")
RESNAPSHOT = "re-run infra/bin/snapshot-label-values (fleet SOCKS proxy up) and commit label-values.json"

# Values a HEALTHY fleet does not produce, because they only exist while the thing an alert is
# about is happening. The snapshot is two weeks of a mostly healthy fleet, so their absence from
# it says nothing about whether the matcher is right. Each entry is (metric, label, value).
EVENT_ONLY_VALUES = {
    # kube-state-metrics publishes a reason series only while a container is in that state.
    ("kube_pod_container_status_waiting_reason", "reason", "CrashLoopBackOff"),
    ("kube_pod_container_status_waiting_reason", "reason", "ErrImagePull"),
    ("kube_pod_container_status_waiting_reason", "reason", "ImagePullBackOff"),
    ("kube_pod_container_status_last_terminated_reason", "reason", "OOMKilled"),
    # NOT PUBLISHED YET, rather than event-only: `flux:resource_info` is recorded from the
    # `gotk_<kind>_info` series kube-state-metrics publishes once movies-gitops gives it the
    # custom-resource-state config for Flux's objects (see the `flux-objects` group in flux.rules).
    # `ready` and `suspended` are the Ready condition's status and `spec.suspend` verbatim.
    # Re-snapshot once the series exists; `ready="False"` then stays here as event-only.
    ("flux:resource_info", "ready", "False"),
    ("flux:resource_info", "suspended", "true"),
    # NOT PUBLISHED YET (2026-10-21): the poster probes and the web's poster census are new with
    # posters.rules, so no `kind="poster"` probe and no `poster_host` series exist to snapshot.
    # `kind` is what synthetic_probe_targets.py writes; `none`/`other` are the census's two fixed
    # labels (PosterCensus). Re-snapshot once monitoring-1 and the web pods run
    # them, then drop these.
    ("probe_success", "kind", "poster"),
    # ...and the control probes (synthetic-probes.rules, ProbeSourceDegraded), new the same day.
    ("probe_success", "kind", "control"),
    ("probe_http_status_code", "kind", "control"),
    ("probe_duration_seconds", "kind", "control"),
    ("probe_http_status_code", "kind", "poster"),
    ("probe_http_uncompressed_body_length", "kind", "poster"),
    ("kinowo_web_films_by_poster_host", "poster_host", "none"),
    ("country_poster_host:web_films:share", "poster_host", "none"),
    ("country_poster_host:web_films:share", "poster_host", "other"),
    # NOT PUBLISHED YET (2026-12-07): the log-rate gauges are new with log-rates.rules (roles/log-rates.nix writes them on
    # monitoring-1), so the fleet has no series to snapshot. `app` is the log line's own field (worker-<cc>, web-<cc>) and
    # `vhost` Caddy's request host. Re-snapshot once the timer has run, then drop these.
    *{("kinowo_log_warn_lines", "app", f"worker-{cc}") for cc in ("de", "es", "pl", "uk", "us")},
    ("kinowo_log_caddy_502_lines", "vhost", "registry.kinowo.net"),
    # NOT PUBLISHED YET (2026-10-22): the identity regression gauges are new with
    # identity-regressions.rules (roles/identity-regressions.nix writes them on monitoring-1), so the
    # fleet has no series to snapshot. `country` is the take-change lines' own field. Re-snapshot once
    # the timer has run, then drop these.
    ("kinowo_identity_build_net_lost", "country", "de"),
    ("kinowo_identity_build_net_lost", "country", "uk"),
    # NOT PUBLISHED YET (2026-10-25): a take change's cause (services.identity.TakeCauses) is new on the build
    # gauge's `cause` label, so the fleet has no such series to snapshot. Re-snapshot once monitoring-1 runs it,
    # then drop this. (The worker's own families need no entry here: the metric catalogue declares their values.)
    ("kinowo_identity_build_net_lost", "cause", "code"),
    # NOT SNAPSHOTTED YET (2026-10-25): CI's build timings carried `ref` from the start, but only the dashboards'
    # templated `ref=~"$ref"` read it, which the snapshot does not record; ci-build-times.rules is its first literal
    # matcher. `runner_wait` and `kinowo_ci_run_number` are new with it (scripts/ci/ci_timings.py). Re-snapshot, then
    # drop these.
    *{(metric, "ref", value) for metric in ("kinowo_ci_job_seconds", "kinowo_ci_run_seconds", "kinowo_ci_step_seconds",
                                           "kinowo_ci_run_number")
      for value in ("main", "branch")},
    ("kinowo_ci_run_seconds", "measure", "runner_wait"),
    # NOT PUBLISHED YET (2026-11-06): kinowo_ci_job_queue_seconds and the `runner` label are new with the self-hosted
    # ci-runner comparison (scripts/ci/ci_timings.py). Re-snapshot once monitoring-1 holds them, then drop these.
    ("kinowo_ci_job_queue_seconds", "conclusion", "success"),
    ("kinowo_ci_job_queue_seconds", "workflow", "Identity model convergence"),
    # NOT PUBLISHED YET (2026-11-10): `switch_failed` is new with nixos-auto-apply's half-applied-switch verdict
    # (AutoApplySwitchFailed), and the snapshot holds no blocked host's `reason` at all. Re-snapshot once a host
    # has published it, then drop this.
    ("nixos_auto_apply_blocked_reason", "reason", "switch_failed"),
    # NOT PUBLISHED YET (2026-11-27): the code-quality series (scripts/ci/quality_metrics.py, pushed over OTLP after
    # each Main run on main) are new with apps/code-quality.json, so the snapshot has none. Re-snapshot once
    # monitoring-1 holds them, then drop these.
    *{(metric, "family", value) for metric in ("kinowo_quality_rows", "kinowo_quality_sum")
      for value in ("quality", "design", "migration", "ceilings")},
    ("kinowo_quality_rows", "measure", "effect-.*"),
    # HISTORY, not a value: the write burst had no `trigger` label before 7d59bc7e3, and
    # ReadModelProjectionWritePerCallHigh's `trigger=~"stream|"` keeps the empty branch so the
    # unlabelled series it fired on can still be replayed (alert-incidents.yml).
    ("kinowo_worker_readmodel_write_burst_seconds_count", "trigger", ""),
    ("kinowo_worker_readmodel_write_burst_seconds_sum", "trigger", ""),
    # HISTORY, not a value: the census recording has carried `summarised_by: min2h` since 2026-11-18, and
    # CityDarkInBothTiers reads its label-less samples from before that (`summarised_by=""`) for the part of
    # its six days the hourly min2h has not recorded (runtime-invariants.rules). Never in a snapshot.
    ("country_city:worker_movies_served:films", "summarised_by", ""),
    # NOT PUBLISHED YET (2026-11-07): the exporter's collstats collector is new with 50d03f0341 and is
    # enabled for the identity_retained collections only (roles/mongodb-exporter.nix), so the fleet has no
    # `mongodb_collstats_*` series to snapshot until mongo-1 runs it (mongodb.rules' IdentityRetained*).
    # Re-snapshot once it does, then drop these.
    *{(metric, "collection", "identity_retained")
      for metric in ("mongodb_collstats_storageStats_storageSize", "mongodb_collstats_storageStats_totalIndexSize",
                     "mongodb_collstats_storageStats_count")},
    # NOT PUBLISHED YET (2026-11-12): CoreDNS is scraped from the `coredns` job roles/prometheus.nix adds, so the
    # fleet has no `coredns_*` series to snapshot until monitoring-1 runs it (k3s.rules' CoreDns*). The values are
    # CoreDNS's own (`curl 10.43.0.10:9153/metrics` on monitoring-1). Re-snapshot once it does, then drop these.
    *{(metric, "job", "coredns")
      for metric in ("coredns_dns_responses_total", "coredns_proxy_request_duration_seconds_count")},
    *{(metric, "rcode", "SERVFAIL")
      for metric in ("coredns_dns_responses_total", "coredns_proxy_request_duration_seconds_count")},
    # COLLECTORS ABSENT FROM THE SNAPSHOT: the GC alerts (jvm-heap.rules) name every HotSpot
    # collector's old-generation bean and pool, so a collector change in infra/jvm/<tier>.options
    # keeps them covering the tier instead of silently matching nothing. The snapshot predates the
    # workers' move from SerialGC to Parallel (2026-10-24, `PS MarkSweep` / `PS Old Gen`, which prod
    # does publish now); web runs G1. Re-snapshot, then drop the PS values here: ZGC and Shenandoah
    # stay until a tier runs them.
    *{(metric, "gc", value) for metric in ("jvm_gc_collection_seconds_count", "jvm_gc_collection_seconds_sum")
      for value in ("PS MarkSweep", "ZGC Major Cycles", "ZGC Cycles", "ZGC Minor Cycles", "Shenandoah Cycles")},
    *{(metric, "pool", value) for metric in ("jvm_memory_pool_collection_used_bytes", "jvm_memory_pool_max_bytes", "jvm_memory_pool_used_bytes")
      for value in ("PS Old Gen", "ZGC Old Generation")},
}


def mount_stripped(route):
    """`/uk/api/me/state` and `/api/me/state` are one handler served under two mounts."""
    return re.sub(r"^/[a-z]{2}(?=/)", "", route)


def enrichment_row(service):
    """Chain-wide `Cineworld Enrichment` and per-venue `Kino Muza|enrichment` are both a detail
    enrichment check, not a venue scrape -- whatever separator the row happens to be named with."""
    return "enrichment" if re.search(r"(?i)[ |]enrichment$", service) else None


# label -> (the function mapping a value to its shape or None, which matchers must honour it).
#
# ALL: any matcher that names one value of a shape must name all of them. A route is one handler
# whichever country mount serves it, so `route=~"/api/me.*"` (Poland only) is always a bug.
# EXCLUSIONS: only a NEGATIVE matcher must. An exclusion list that drops "not a scrape" rows has
# to drop every spelling of them -- missing one is the CinemaScrapeFailureShareHigh bug -- while a
# positive matcher may deliberately pick one kind: ChainEnrichmentFailing reads only the chain-wide
# `.* Enrichment` rows, and that is its scope, not an omission.
ALL, EXCLUSIONS = "all", "exclusions"
SHAPES = {
    "route": (mount_stripped, ALL),
    "service": (enrichment_row, EXCLUSIONS),
}


def load_snapshot():
    """The fleet's values, and beside them every value the application code declares (app_metrics_catalogue.py).

    A declared value is real by construction: the code seeds its series at boot, so the first scrape of a release
    that adds it publishes it. A new worker or web metric is therefore checked against what it declares the day it
    lands, with no "NOT PUBLISHED YET" exemption waiting on a re-snapshot -- and a matcher naming a value the code
    neither declares nor the fleet ever produced still fails."""
    with open(SNAPSHOT, encoding="utf-8") as handle:
        metrics = json.load(handle)["metrics"]
    for labels in metrics.values():
        for label, values in list(labels.items()):
            if isinstance(values, dict):
                labels[label] = metrics[values["same_as"]][label]
    for metric, declared in app_metrics_catalogue.declared_values().items():
        labels = metrics.setdefault(metric, {})
        for label, values in declared.items():
            labels[label] = sorted(set(labels.get(label, [])) | set(values))
    return metrics


def branches(pattern):
    """The top-level `|` alternatives of a regex, or the whole pattern if it has none."""
    parts, depth, current, escaped = [], 0, "", False
    for char in pattern:
        if escaped:
            current, escaped = current + char, False
            continue
        if char == "\\":
            current, escaped = current + char, True
            continue
        if char in "([":
            depth += 1
        elif char in ")]":
            depth -= 1
        if char == "|" and depth == 0:
            parts.append(current)
            current = ""
        else:
            current += char
    return parts + [current]


def uses(snapshot):
    """(where, selector, metric, matcher) for every literal label matcher, per metric it reads."""
    for where, expr in promql_selectors.all_expressions():
        for selector in promql_selectors.selectors(expr):
            name = selector.name_matcher
            metrics = [name.value] if name is not None and name.op == "=" else selector.metrics(snapshot)
            for metric in metrics:
                for matcher in selector.label_matchers:
                    if not matcher.is_templated:
                        yield where, selector, metric, matcher


class LabelMatchersAgainstTheFleet(unittest.TestCase):

    def setUp(self):
        self.snapshot = load_snapshot()

    def test_every_matched_label_is_in_the_snapshot(self):
        missing = sorted({"%s{%s}: %s" % (metric, matcher.label, where)
                          for where, _, metric, matcher in uses(self.snapshot)
                          if matcher.label not in self.snapshot.get(metric, {})
                          and (metric, matcher.label) not in {(m, l) for m, l, _ in EVENT_ONLY_VALUES}})
        self.assertEqual([], missing, "\nno real values for these (metric, label) pairs -- either the "
                         "label does not exist on the metric, or %s:\n%s" % (RESNAPSHOT, "\n".join(missing)))

    def test_every_pattern_names_a_value_the_fleet_produces(self):
        # Each `|` alternative on its own: a typo in one branch of a long exclusion list is exactly
        # as silent as a typo in the whole thing.
        problems = set()
        for where, selector, metric, matcher in uses(self.snapshot):
            values = self.snapshot.get(metric, {}).get(matcher.label)
            if values is None:
                continue
            alternatives = branches(matcher.value) if matcher.is_regex else [matcher.value]
            for alternative in alternatives:
                if (metric, matcher.label, alternative) in EVENT_ONLY_VALUES:
                    continue
                probe = promql_selectors.Matcher(matcher.label, "=~" if matcher.is_regex else "=", alternative)
                if not any(probe.selects(v) for v in values):
                    problems.add("%s: %s{%s} -- %r matches no real %s value"
                                 % (where, metric, matcher, alternative, matcher.label))
        self.assertEqual([], sorted(problems), "\n" + "\n".join(sorted(problems)))

    def test_no_matcher_splits_values_of_one_shape(self):
        problems = set()
        for where, selector, metric, matcher in uses(self.snapshot):
            shape_of, applies_to = SHAPES.get(matcher.label, (None, None))
            values = self.snapshot.get(metric, {}).get(matcher.label)
            if shape_of is None or values is None or (applies_to == EXCLUSIONS and not matcher.is_negative):
                continue
            groups = {}
            for value in values:
                shape = shape_of(value)
                if shape is not None:
                    groups.setdefault(shape, []).append(value)
            for shape, members in sorted(groups.items()):
                taken = [v for v in members if matcher.selects(v)]
                if taken and len(taken) != len(members):
                    left = [v for v in members if not matcher.selects(v)]
                    problems.add("%s: %s{%s} names %s but not %s, which is the same %s"
                                 % (where, metric, matcher, taken[:3], left[:3], matcher.label))
        self.assertEqual([], sorted(problems), "\n" + "\n".join(sorted(problems)))


class TheCatalogueDeclaresValuesTheFleetHasNotPublished(unittest.TestCase):

    def test_a_declared_value_counts_and_an_undeclared_one_does_not(self):
        # The positive control for load_snapshot's merge: a seeded label value is accepted before any fleet series
        # carries it, `job` comes from the family's tier, and a value nothing declares is still absent.
        snapshot = load_snapshot()
        validated = snapshot["kinowo_worker_identity_agreement_validated_total"]
        self.assertIn("drifted", validated["result"])
        self.assertNotIn("misread", validated["result"])
        self.assertEqual(["kinowo-worker"], snapshot["kinowo_worker_telegram_notifications_total"]["job"])
        self.assertIn("5xx", snapshot["kinowo_web_http_requests_total"]["status"])


class ShapeFunctions(unittest.TestCase):
    """The shape functions themselves, on the values that motivated them."""

    def test_a_route_and_its_mounted_copies_are_one_shape(self):
        self.assertEqual({"/api/me/state"},
                         {mount_stripped(r) for r in ("/api/me/state", "/uk/api/me/state", "/us/api/me/state")})
        self.assertEqual("/", mount_stripped("/de/"))
        self.assertEqual("/:city/movies", mount_stripped("/:city/movies"))

    def test_both_enrichment_spellings_are_one_shape(self):
        self.assertEqual("enrichment", enrichment_row("Cineworld Enrichment"))
        self.assertEqual("enrichment", enrichment_row("Kino Muza|enrichment"))
        self.assertIsNone(enrichment_row("Kino Muza"))
        self.assertIsNone(enrichment_row("TMDB"))

    def test_the_snapshot_holds_both_shapes_it_is_checked_for(self):
        # If a re-snapshot ever loses the mounted routes or the chain-wide enrichment rows, the
        # shape check above silently has nothing to compare -- fail here instead.
        snapshot = load_snapshot()
        routes = snapshot["kinowo_web_http_requests_total"]["route"]
        self.assertIn("/uk/api/me/state", routes)
        self.assertIn("/api/me/state", routes)
        services = snapshot["kinowo_uptime_recent_failures"]["service"]
        self.assertTrue(any(s.endswith(" Enrichment") for s in services))
        self.assertTrue(any(s.endswith("|enrichment") for s in services))


if __name__ == "__main__":
    unittest.main(verbosity=2)
