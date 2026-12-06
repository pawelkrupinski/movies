#!/usr/bin/env python3
"""The provisioned Grafana dashboards, checked without a Grafana.

WHY THIS EXISTS. A dashboard is 100KB of hand-edited JSON that nothing else in this tree looks at:
`nix eval` type-checks the module that COPIES the directory, never the documents inside it, and
Grafana's own reaction to a bad one is to log a line at startup and carry on with the dashboards it
could read. So the failure mode is a page that is quietly missing a panel -- or, worse, one whose
panels are stacked on top of each other because a `gridPos.y` was not bumped -- and the only
witness is somebody opening the page during an incident, which is the worst possible moment to find
out.

Everything here is a structural invariant that a hand-edit breaks and a human review misses:
duplicate panel ids, overlapping tiles, a target with no query, a datasource uid that no
provisioning file defines. It says nothing about whether a PromQL expression is TRUE -- that needs
a Prometheus with the fleet's series in it, which this deliberately does not have.

Run: python3 infra/test/test_dashboards.py   (also run by infra/bin/check)
"""

import json
import os
import re
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import app_metrics_catalogue  # noqa: E402
from promql_selectors import seconds  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
DASHBOARD_DIR = os.path.join(HERE, "..", "nix", "files", "monitoring", "grafana", "dashboards")
GRAFANA_ROLE = os.path.join(HERE, "..", "nix", "modules", "roles", "grafana.nix")
PROMETHEUS_ROLE = os.path.join(HERE, "..", "nix", "modules", "roles", "prometheus.nix")
PROMETHEUS_TARGETS = os.path.join(HERE, "..", "nix", "modules", "roles", "prometheus-targets.nix")
HOSTS_DIR = os.path.join(HERE, "..", "nix", "hosts")
MONITORING_HOST = os.path.join(HOSTS_DIR, "monitoring-1", "default.nix")
MONITORING_FILES = os.path.join(HERE, "..", "nix", "files", "monitoring")

# Everywhere a Prometheus job name is defined: the static config, the app scrape file, and the
# scrape.d generators that build a job out of a NixOS option.
JOB_NAME_SOURCES = [
    os.path.join(MONITORING_FILES, "prometheus.yaml"),
    os.path.join(MONITORING_FILES, "scrape-kinowo-apps.yaml"),
    PROMETHEUS_ROLE,
    PROMETHEUS_TARGETS,
]

# The uids roles/grafana.nix provisions. A panel pointing at anything else renders "Datasource not
# found" -- which reads exactly like a broken query, so it is worth failing here instead.
PROVISIONED_DATASOURCE_UIDS = {"local-prometheus", "victorialogs"}

# Panels that carry no query and so need no datasource or targets.
PROSE_PANEL_TYPES = {"row", "text"}


def dashboards():
    """Every provisioned dashboard, as (relative path, parsed document)."""
    found = []
    for folder in sorted(os.listdir(DASHBOARD_DIR)):
        folder_path = os.path.join(DASHBOARD_DIR, folder)
        if not os.path.isdir(folder_path):
            continue
        for name in sorted(os.listdir(folder_path)):
            if not name.endswith(".json"):
                continue
            path = os.path.join(folder_path, name)
            with open(path, encoding="utf-8") as handle:
                found.append(("%s/%s" % (folder, name), json.load(handle)))
    return found


def query_panels(document):
    """The panels that ask Prometheus something -- rows and text banners excluded.

    DESCENDS INTO ROWS, and that is the whole point of the function. A COLLAPSED row
    keeps its children inside its own `panels` list instead of at the top level, so a
    helper reading only `document["panels"]` sees whichever rows happen to be expanded
    and silently skips every panel in the rest.

    On apps/fly-overview.json that was 49 of 61 query panels. The coverage tests below
    reported four panels missing -- the mongod internals, both machines' host
    resources, the answering-vs-configured target counts -- every one of which had
    been on the dashboard the whole time, inside a collapsed row. Four red assertions
    naming panels that exist is the loud half; the quiet half is that the structure
    tests were checking a fifth of the dashboard and passing.
    """
    def walk(panels):
        for panel in panels:
            if panel.get("type") == "row":
                yield from walk(panel.get("panels", []))
            elif panel.get("type") not in PROSE_PANEL_TYPES:
                yield panel

    return list(walk(document["panels"]))


class EveryCatalogueFamilyIsCharted(unittest.TestCase):
    """Every worker and web family the metric catalogue declares is drawn on a provisioned dashboard -- the panel half
    of a metric's one declaration (app_metrics_catalogue.py), checked here too so an infra-only change that drops a
    panel fails in the job that ships the dashboards, not only in the application's GrafanaMetricCoverageSpec."""

    def test_every_declared_family_is_on_a_panel(self):
        text = "\n".join(json.dumps(document) for _, document in dashboards())
        declared = app_metrics_catalogue.families()
        self.assertGreater(len(declared), 150)  # both tiers' files are read
        uncharted = sorted(name for name in declared if name not in text)
        self.assertEqual([], uncharted, "declared by the code and drawn on no dashboard -- add a panel: %s" % uncharted)


class DashboardStructure(unittest.TestCase):
    """Invariants every dashboard in the tree has to hold, whatever it is about."""

    def setUp(self):
        self.dashboards = dashboards()
        self.assertTrue(self.dashboards, "no dashboards found under %s" % DASHBOARD_DIR)

    def test_every_dashboard_parses_and_has_a_uid(self):
        # The uid is what a bookmark and every alert notification's link is built from, so a
        # dashboard that loses one is reachable only by searching for its title.
        seen = {}
        for path, document in self.dashboards:
            uid = document.get("uid")
            self.assertTrue(uid, "%s has no uid" % path)
            self.assertNotIn(uid, seen, "%s and %s share uid %r" % (path, seen.get(uid), uid))
            seen[uid] = path
            self.assertTrue(document.get("title"), "%s has no title" % path)
            self.assertIsInstance(document.get("panels"), list, "%s has no panel list" % path)

    def test_panel_ids_are_unique_within_a_dashboard(self):
        # Grafana keys panel links, and its own edit/duplicate machinery, on the id. Two panels
        # sharing one is not an error at load time -- it is a page where the wrong panel opens.
        for path, document in self.dashboards:
            ids = [p.get("id") for p in document["panels"]]
            self.assertNotIn(None, ids, "%s has a panel with no id" % path)
            duplicates = sorted({i for i in ids if ids.count(i) > 1})
            self.assertEqual([], duplicates, "%s reuses panel id(s) %s" % (path, duplicates))

    def test_no_two_panels_occupy_the_same_grid_cell(self):
        # THE BUG THIS FILE WAS WRITTEN FOR. Appending a panel means picking a `y` below everything
        # else; get it wrong and Grafana silently reflows the page, pushing unrelated panels around
        # and sometimes hiding one behind another. It renders, so it passes review.
        for path, document in self.dashboards:
            occupied = {}
            collisions = set()
            for panel in document["panels"]:
                pos = panel["gridPos"]
                for y in range(pos["y"], pos["y"] + pos["h"]):
                    for x in range(pos["x"], pos["x"] + pos["w"]):
                        if (x, y) in occupied:
                            collisions.add((occupied[(x, y)], panel.get("title")))
                        occupied[(x, y)] = panel.get("title")
            self.assertEqual(set(), collisions, "%s overlaps: %s" % (path, sorted(collisions)))

    def test_panels_stay_inside_the_24_column_grid(self):
        for path, document in self.dashboards:
            for panel in document["panels"]:
                pos = panel["gridPos"]
                self.assertLessEqual(
                    pos["x"] + pos["w"], 24,
                    "%s: %r runs past the right edge" % (path, panel.get("title")))

    def test_every_query_panel_names_a_provisioned_datasource(self):
        for path, document in self.dashboards:
            for panel in query_panels(document):
                sources = [panel.get("datasource")] + [
                    t.get("datasource") for t in panel.get("targets", [])
                ]
                for source in sources:
                    self.assertIsNotNone(
                        source, "%s: %r has a target with no datasource" % (path, panel.get("title")))
                    self.assertIn(
                        source.get("uid"), PROVISIONED_DATASOURCE_UIDS,
                        "%s: %r reads unprovisioned datasource %r"
                        % (path, panel.get("title"), source.get("uid")))

    def test_every_query_panel_asks_something(self):
        for path, document in self.dashboards:
            for panel in query_panels(document):
                targets = panel.get("targets") or []
                self.assertTrue(targets, "%s: %r has no targets" % (path, panel.get("title")))
                for target in targets:
                    query = target.get("expr") or target.get("query")
                    self.assertTrue(
                        query and query.strip(),
                        "%s: %r has an empty query" % (path, panel.get("title")))

    def test_every_panel_says_what_it_is_for(self):
        # The house style on these dashboards: each panel carries a description explaining what the
        # line means and what shape is unhealthy. It is the only documentation an operator has at
        # 03:00, and a panel added without one is a panel nobody trusts.
        for path, document in self.dashboards:
            for panel in query_panels(document):
                self.assertTrue(
                    (panel.get("description") or "").strip(),
                    "%s: %r has no description" % (path, panel.get("title")))

    def test_every_dashboard_marks_deploys(self):
        # .github/actions/mark-grafana-deploy posts an org-wide annotation tagged "deploy" on every
        # rollout, but Grafana draws one only on a dashboard that queries that tag. Without the query
        # a step in a chart cannot be told apart from the deploy that caused it.
        for path, document in self.dashboards:
            queries = document.get("annotations", {}).get("list", [])
            self.assertTrue(
                any(query.get("type") == "tags" and "deploy" in (query.get("tags") or [])
                    and query.get("enable") and not query.get("hide")
                    for query in queries),
                "%s draws no deploy markers: add the \"Deploys\" tags annotation" % path)

    def test_the_datasource_allowlist_matches_what_grafana_provisions(self):
        # Keeps the constant above honest: if a datasource is added or renamed in roles/grafana.nix
        # and not here, the checks above start rejecting valid panels.
        with open(GRAFANA_ROLE, encoding="utf-8") as handle:
            declared = set(re.findall(r'^\s*uid = "([a-z0-9-]+)";', handle.read(), re.MULTILINE))
        self.assertEqual(
            PROVISIONED_DATASOURCE_UIDS, declared,
            "roles/grafana.nix provisions %s; this file allows %s"
            % (sorted(declared), sorted(PROVISIONED_DATASOURCE_UIDS)))


class AgentctlBoardReadsTheEventsAgentctlShips(unittest.TestCase):
    """apps/agentctl-checks.json counts `source:agentctl` lines that `agentctl analyze --type check|queue` posts from the laptop
    (the agentctl repository, lib/agentctl/checkevents.py and queueevents.py). A record name typed here that agentctl does not
    ship draws an empty panel that reads as a quiet pipeline, so the names are held to the ones it documents."""

    SHIPPED = {"agentctl.check", "agentctl.check_followup", "agentctl.check_escape", "agentctl.drift_red", "agentctl.change_lead",
               "agentctl.queue_segment", "agentctl.queue_depth"}

    def test_every_record_a_panel_names_is_one_agentctl_ships_and_every_one_is_charted(self):
        document = dict(dashboards())["apps/agentctl-checks.json"]
        named = set()
        for panel in query_panels(document):
            for target in panel["targets"]:
                named.update(re.findall(r"agentctl\.[a-z_]+", target["expr"]))
        self.assertEqual(self.SHIPPED, named)

    def test_every_query_selects_the_agentctl_stream_and_a_stats_range_has_a_step(self):
        document = dict(dashboards())["apps/agentctl-checks.json"]
        for panel in query_panels(document):
            for target in panel["targets"]:
                self.assertTrue(target["expr"].startswith("source:agentctl "), panel["title"])
                if target["queryType"] == "statsRange":
                    self.assertTrue(target.get("step"), "%s: a stats range needs its step" % panel["title"])


class DashboardsAgainstTheFleet(unittest.TestCase):
    """The literals a panel filters on, checked against the fleet that has to produce them.

    A PromQL selector that names a host, a job or a mountpoint which does not exist is not an
    error anywhere: Prometheus answers an empty result, Grafana draws "No data", and the panel is
    indistinguishable from one whose subject is genuinely quiet. These are the three literals that
    are typed by hand into a query and defined somewhere else in this tree, so they are the three
    that can silently drift.
    """

    def setUp(self):
        self.dashboards = dashboards()

    def queries(self):
        for path, document in self.dashboards:
            for panel in query_panels(document):
                for target in panel.get("targets", []):
                    query = target.get("expr") or target.get("query") or ""
                    yield path, panel.get("title"), query

    @staticmethod
    def literals(query, label):
        """Every value `label` is pinned to, across `=` and `=~` alternations. Negations skipped."""
        found = set()
        for match in re.finditer(r'\b%s=~?"([^"]*)"' % label, query):
            found.update(match.group(1).split("|"))
        return {v for v in found if v}

    def test_every_host_a_panel_filters_on_is_a_scrape_target(self):
        # The `host` label exists only because roles/prometheus.nix attaches it to the `node` and
        # `mongodb` jobs from this list. A machine renamed here and not in a dashboard leaves the
        # dashboard drawing nothing about a machine that is running perfectly.
        with open(MONITORING_HOST, encoding="utf-8") as handle:
            known = set(re.findall(r'host = "([^"]+)";', handle.read()))
        self.assertTrue(known, "no nodeTargets found in %s" % MONITORING_HOST)
        for path, title, query in self.queries():
            for host in self.literals(query, "host"):
                self.assertIn(host, known,
                              "%s: %r filters on host=%r, which no scrape target declares"
                              % (path, title, host))

    def test_every_mountpoint_a_panel_filters_on_is_mounted_by_some_host(self):
        # A data volume is the one filesystem worth a panel of its own, and its path is written in
        # exactly one other place -- the host's `fileSystems` declaration. Typo either side and the
        # panel is empty on the day the volume fills.
        declared = {"/"}
        for name in sorted(os.listdir(HOSTS_DIR)):
            host_file = os.path.join(HOSTS_DIR, name, "default.nix")
            if not os.path.isfile(host_file):
                continue
            with open(host_file, encoding="utf-8") as handle:
                declared.update(re.findall(r'fileSystems\."([^"]+)"', handle.read()))
        for path, title, query in self.queries():
            for mount in self.literals(query, "mountpoint"):
                self.assertIn(mount, declared,
                              "%s: %r filters on mountpoint=%r, which no host mounts"
                              % (path, title, mount))

    def test_every_job_a_panel_filters_on_is_scraped(self):
        # Job names are spread over the static prometheus.yaml, the app scrape file and the three
        # generators in roles/prometheus.nix. Renaming one is a two-file change, and the half that
        # gets forgotten is always the dashboard.
        known = set()
        for source in JOB_NAME_SOURCES:
            with open(source, encoding="utf-8") as handle:
                text = handle.read()
            known.update(re.findall(r'job_name:\s*"?([\w-]+)"?', text))
            known.update(re.findall(r'job_name = "([\w-]+)"', text))
        self.assertTrue(known, "no job names found; the source list is wrong")
        for path, title, query in self.queries():
            for job in self.literals(query, "job"):
                self.assertIn(job, known,
                              "%s: %r filters on job=%r, which nothing scrapes"
                              % (path, title, job))


class ApplicationDashboardCoverage(unittest.TestCase):
    """What the application-health dashboard has to answer, beyond being well-formed.

    Structure tests keep the page from breaking; this one keeps it from being incomplete. Both
    tiers run on k3s but neither owns its own state: every read and write goes to the single mongod
    on mongo-1, and every line on the page is drawn from series monitoring-1 collected. A dashboard
    that shows the two tiers and neither of those machines cannot distinguish "the application is
    slow" from "the database is saturated" or from "the scrape stopped".
    """

    def setUp(self):
        self.document = dict(dashboards())["apps/application-health.json"]
        self.queries = [
            t.get("expr") or ""
            for p in query_panels(self.document)
            for t in p.get("targets", [])
        ]

    def assertQueried(self, needle):
        self.assertTrue(any(needle in q for q in self.queries),
                        "no panel on apps/application-health.json queries %r" % needle)

    def test_it_shows_every_projection_trigger_the_alert_leaves_out(self):
        # ReadModelProjectionTriggerUnaccounted compares only the change stream's projections
        # against the three cursors; every other trigger re-projects rows no event asked for (the
        # heals fired it on 2026-09-19, the derivation pass on 2026-09-26, each before it had a line
        # of its own). Panels 47 and 48 are where its description sends the reader, so both must draw the
        # projections that are NOT the stream's beside the rest.
        panels = {p.get("id"): p for p in query_panels(self.document)}
        exprs = {panel_id: [t.get("expr") or "" for t in panels[panel_id].get("targets", [])]
                 for panel_id in (47, 48)}
        self.assertTrue(any("sum by (trigger) (rate(kinowo_worker_readmodel_project_calls_total" in e
                            for e in exprs[47]),
                        "panel 47 does not split readmodel_project_calls by trigger")
        self.assertTrue(any("kinowo_worker_readmodel_project_calls_total" in e and 'trigger!="stream"' in e
                            for e in exprs[48]),
                        "panel 48 does not draw the projections no event asked for")

    def test_it_shows_the_database_host_resources(self):
        for metric in ("node_cpu_seconds_total", "node_memory_MemAvailable_bytes",
                       "node_filesystem_avail_bytes"):
            self.assertQueried('%s{host="mongo-1"' % metric)

    def test_it_shows_what_mongod_itself_reports(self):
        # Host metrics say the machine is fine; these say the database is. The difference is the
        # whole reason mongodb_exporter exists -- see roles/mongodb-exporter.nix.
        for metric in ("mongodb_ss_wt_cache_bytes_currently_in_the_cache",
                       "mongodb_ss_opcounters",
                       "mongodb_ss_opLatencies_latency",
                       "mongodb_ss_wt_concurrentTransactions_out"):
            self.assertQueried(metric)

    def test_it_shows_the_monitoring_box_that_produces_it(self):
        for metric in ("node_cpu_seconds_total", "node_filesystem_avail_bytes"):
            self.assertQueried('%s{host="monitoring-1"' % metric)
        self.assertQueried("prometheus_tsdb_storage_blocks_bytes")
        self.assertQueried('process_resident_memory_bytes{job=~"prometheus|grafana|alertmanager"}')

    def test_it_can_tell_a_dead_application_from_a_dead_scrape(self):
        # Every other panel goes flat for both reasons. Without a target-count panel the page
        # cannot say which happened, which is the one question an incident opens with.
        self.assertQueried("sum by (job) (up{")
        self.assertQueried("count by (job) (up{")


class CiTimingsDashboard(unittest.TestCase):
    """Every CI timing is on ONE board (user, 2026-10-14): the identity model convergence lane per country first --
    the lane with a 10-minute target -- then a row per build. Two boards split one question, how long CI takes, in two."""

    def boards_querying(self, needle):
        return sorted(name for name, document in dashboards()
                      if any(needle in (t.get("expr") or "") for p in query_panels(document) for t in p.get("targets", [])))

    def test_one_board_charts_every_ci_timing(self):
        # The timings, not `kinowo_ci_http_calls`: CI's external calls are charted beside production's (kinowo-http.json).
        for family in ("kinowo_ci_run_seconds", "kinowo_ci_job_seconds", "kinowo_ci_step_seconds", "kinowo_ci_phase_seconds",
                       "kinowo_ci_job_cpu_busy_ratio", "kinowo_ci_job_cpu_seconds"):
            self.assertEqual(self.boards_querying(family), ["apps/ci-builds.json"], family)

    def test_it_shows_which_jobs_are_cpu_bound_and_which_wait(self):
        # The owner (2026-11-22): CPU usage per CI job. Utilisation per job (every build's own row), CPU-seconds per run
        # (the jobs' sum, one point per run: every sample is stamped at the run's start), utilisation per runner type.
        exprs = {(p.get("title"), t["expr"]) for p in query_panels(dict(dashboards())["apps/ci-builds.json"])
                 for t in p.get("targets", [])}
        self.assertTrue(any("$workflow" in title and "kinowo_ci_job_cpu_busy_ratio{workflow=\"$workflow\"" in e
                            for title, e in exprs), "no CPU utilisation per job in each build's row")
        self.assertTrue(any(e.startswith("sum by (workflow, runner, ref)") and "kinowo_ci_job_cpu_seconds" in e
                            for _, e in exprs), "no CPU-seconds per run")
        self.assertTrue(any("by (runner, ref)" in e and "kinowo_ci_job_cpu_busy_ratio" in e for _, e in exprs),
                        "no CPU utilisation per runner type")

    def test_it_shows_convergence_per_country_and_every_build(self):
        document = dict(dashboards())["apps/ci-builds.json"]
        self.assertEqual({"workflow", "ref", "runner", "country"}, {v["name"] for v in document["templating"]["list"]})
        self.assertEqual(["apps/ci-builds.json"], self.boards_querying("kinowo_ci_phase_seconds"))
        rows = [p for p in document["panels"] if p["type"] == "row"]
        self.assertEqual([None, None, "workflow"], [r.get("repeat") for r in rows])

    def test_every_ci_panel_is_split_by_runner_and_ref(self):
        # The owner (2026-11-08): build stats split by where it ran (hosted / ci-runner) and main vs branch. Every panel
        # reading a timing family filters on the Runner variable and names the runner and the ref in its legend, save the
        # two that are main-only by design (Main's runner wait, the main run index).
        document = dict(dashboards())["apps/ci-builds.json"]
        main_only = {18, 19}
        for panel in query_panels(document):
            if panel.get("id") in main_only:
                continue
            for target in panel.get("targets", []):
                if "kinowo_ci_" not in (target.get("expr") or ""):
                    continue
                where = "%s: %s" % (panel.get("title"), target["expr"])
                self.assertIn('runner=~"$runner"', target["expr"], where)
                self.assertIn("{{runner}}", target["legendFormat"], where)
                self.assertIn("{{ref}}", target["legendFormat"], where)
        self.assertTrue(any("kinowo_ci_job_queue_seconds" in t["expr"] and "$workflow" in t["expr"]
                            for p in query_panels(document) for t in p.get("targets", [])), "no queue-time panel per build")

    def test_it_shows_whether_a_build_grew_over_the_90_days_prometheus_keeps(self):
        # "whether the build duration sustainably grew over time" (user, 2026-10-14): a rolling median of successful
        # runs, every build and every convergence country, over all the history Prometheus keeps (roles/prometheus.nix).
        document = dict(dashboards())["apps/ci-builds.json"]
        trends = [p for p in query_panels(document) if p.get("timeFrom") == "90d"]
        exprs = [t["expr"] for p in trends for t in p["targets"]]
        for metric in ("kinowo_ci_run_seconds", "kinowo_ci_job_seconds"):
            self.assertTrue(any(metric in e and "quantile_over_time(0.5" in e and "[7d]" in e and 'conclusion="success"' in e
                                for e in exprs), "no 7-day median trend of %s" % metric)


class InProcessRecencyGauges(unittest.TestCase):
    """A "when did X last happen" gauge held in a pod's memory forgets on every restart.

    `kinowo_web_route_last_called_seconds` is the retirement signal for every route: "no
    calls in N days" is what says one can go. But the web pod only knows about calls since
    IT booted, so a panel reading the raw gauge can never show
    more than the pod's uptime -- every deploy resets it to "no calls since boot", and the
    thirty-day reading the decision needs never arrives. Prometheus remembers across
    restarts; the panel has to ask it, with a `max_over_time` over the whole window.
    """

    RECENCY_GAUGES = ("kinowo_web_route_last_called_seconds", "kinowo_web_legacy_address_last_called_seconds")

    def test_a_recency_panel_reads_across_pod_restarts(self):
        exprs = [
            target.get("expr", "")
            for _, document in dashboards()
            for panel in query_panels(document)
            for target in panel.get("targets", [])
        ]
        for gauge in self.RECENCY_GAUGES:
            reading = [e for e in exprs if gauge in e]
            self.assertTrue(reading, "no panel reads %s" % gauge)
            for expr in reading:
                self.assertRegex(expr, r"max_over_time\(\s*%s(\{[^}]*\})?\[\d+d\]\)" % gauge,
                                 "%s is read raw, so every pod restart resets it: %s" % (gauge, expr))


class InputGateWaitsCoverage(unittest.TestCase):
    """The identity model's input gate holds a new or changed listing on its own questions -- since 2026-11-11 the
    posters of the films its own searches find among them -- and two alerts watch how long: IdentityInputGateStuck (the
    oldest wait past the bound) and IdentityInputGateWaitsLong (listings taken in at ModelInputGate.MaxHold, 10 min).
    Worker diagnostics charts both against their lines, read from the rule itself, so a threshold changed in the rule
    and not on the chart fails here instead of drawing a line nothing pages on."""

    RULES = os.path.join(HERE, "..", "nix", "files", "monitoring", "rules", "identity-agreement.rules")
    MAX_HOLD_SECONDS = 600

    def setUp(self):
        document = dict(dashboards())["apps/worker-diagnostics.json"]
        self.panels = [p for p in query_panels(document)
                       if any("kinowo_worker_identity_model_promoted_total" in (t.get("expr") or "") and 'at="bound"' in (t.get("expr") or "")
                              for t in p.get("targets", []))]

    def test_it_charts_the_gates_waits_against_the_bound_and_the_alerts_line(self):
        self.assertEqual(1, len(self.panels), "no single worker-diagnostics panel draws the listings taken in at the gate's bound")
        panel = self.panels[0]
        exprs = [t.get("expr") or "" for t in panel["targets"]]
        self.assertTrue(any("histogram_quantile(0.99" in e and "kinowo_worker_identity_model_hold_seconds_bucket" in e for e in exprs),
                        "the gate's waits panel draws no hold p99")
        self.assertTrue(any("kinowo_worker_identity_model_held_oldest_seconds" in e for e in exprs),
                        "the gate's waits panel draws no oldest wait")
        with open(self.RULES, encoding="utf-8") as handle:
            stuck = re.search(r"held_oldest_seconds\[10m\]\)\)\s*>\s*(\d+)", handle.read())
        self.assertTrue(stuck, "IdentityInputGateStuck no longer reads held_oldest_seconds as this test expects")
        lines = {step.get("value") for step in panel["fieldConfig"]["defaults"]["thresholds"]["steps"]}
        self.assertTrue({self.MAX_HOLD_SECONDS, int(stuck.group(1))} <= lines,
                        "the gate's waits panel draws %s, not the bound (%ds) and IdentityInputGateStuck's line (%ss)"
                        % (sorted(v for v in lines if v is not None), self.MAX_HOLD_SECONDS, stuck.group(1)))


def bar_targets(panel):
    """The targets a timeseries panel draws as BARS: all of them when the panel's default is
    bars, else those whose legend a `byRegexp` bars override COULD match once Grafana fills in
    its `{{label}}` variables. A variable is tried both as a neutral placeholder and as each
    literal word of the override's regex, because the word may be a label VALUE: worker-
    diagnostics panel 33 draws `{{country}} {{outcome}}` as bars for `.*rebuilt.*`, and with
    the placeholder alone this check never saw that series at all."""
    defaults = panel.get("fieldConfig", {}).get("defaults", {}).get("custom", {})
    targets = panel.get("targets", [])
    if defaults.get("drawStyle") == "bars":
        return targets
    patterns = [
        override["matcher"]["options"]
        for override in panel.get("fieldConfig", {}).get("overrides", [])
        if override.get("matcher", {}).get("id") == "byRegexp"
        and any(p.get("id") == "custom.drawStyle" and p.get("value") == "bars"
                for p in override.get("properties", []))
    ]
    def renderings(target, pattern):
        fillers = ["x"] + re.findall(r"[A-Za-z0-9_-]+", pattern)
        return [re.sub(r"\{\{[^}]*\}\}", filler, target.get("legendFormat", "")) for filler in fillers]
    return [t for t in targets
            if any(re.fullmatch(p, legend) for p in patterns for legend in renderings(t, p))]


def longest_scrape_interval():
    """The slowest scrape interval any job is configured with -- the bound a `$__interval` window
    has to clear to hold a sample for every series, whichever job it reads."""
    found = []
    for source in JOB_NAME_SOURCES:
        with open(source, encoding="utf-8") as handle:
            found += re.findall(r'scrape_interval\s*[:=]\s*"?(\d+[smh])"?', handle.read())
    return max(seconds(i) for i in found)


class PanelsReadTheSameAtEveryZoom(unittest.TestCase):
    """What a panel draws must not depend on the time range it is looked at.

    Grafana picks the query step from the zoom: ~15s over an hour, ~1-2 minutes over a day. Three
    panels on worker-diagnostics drew a different story at every zoom, in two ways, and each test
    below is one way, checked on EVERY panel of every dashboard:

    - A SLIDING WINDOW DRAWN AS BARS (panels 27 and 33). `increase(x[30m])` evaluated every step
      is a sliding window -- fine as a line, where it reads as a rate, but as bars one burst is
      counted again by every bar whose trailing half hour contains it. On 2026-09-23 a single boot
      heal of 376 Polish rows (18:22) rendered on panel 27 as a 30-minute block of 376-high bars
      -- fifteen-odd "heals" for one event, right after a deploy. The bucket form is
      `increase(x[$__interval])` on a panel with a minimum `interval`, so step and window are the
      same length and the bars tile.
    - A ONE-SCRAPE SPIKE READ RAW (panel 28). `kinowo_worker_change_stream_apply_lag_seconds` /
      `_apply_pending` are recomputed on every 30s scrape, and a healthy excursion drains in
      seconds, so it is usually ONE nonzero sample. Read raw, each step shows only the sample that
      lands on it: measured 2026-09-23 (US, 16:40-19:05Z), a 30s step showed the 11.5s peak and a
      120s step a 4.4s one -- the hump simply gone. `max_over_time(...[$__interval])` keeps each
      step's worst sample.
    - AND EITHER FIX NEEDS A FLOOR UNDER `$__interval`. At short ranges Grafana's step drops
      below the scrape interval and a `[$__interval]` window holds no sample, which draws as gaps
      that come and go with the zoom. The panel's minimum `interval` must cover the slowest scrape
      -- twice over for rate/increase, which need two samples to say anything.
    """

    # Gauges known to spike for a single scrape. Which gauges do is a fact about the application,
    # not about the dashboard JSON, so it is listed rather than inferred.
    SPIKE_GAUGES = (
        "kinowo_worker_change_stream_apply_lag_seconds",
        "kinowo_worker_change_stream_apply_pending",
    )
    TWO_SAMPLE_FUNCTIONS = ("rate", "irate", "increase", "delta", "idelta", "deriv", "changes", "resets")

    def test_every_bar_counts_only_its_own_interval(self):
        checked = 0
        for path, document in dashboards():
            for panel in query_panels(document):
                # A gauge drawn as bars samples an instant; only a WINDOWED bar can overlap.
                bars = [t for t in bar_targets(panel) if re.search(r"\[[^\]]+\]", t.get("expr", ""))]
                if not bars:
                    continue
                self.assertTrue(panel.get("interval"),
                                "%s panel %r draws bars with no minimum interval, so a bar can be "
                                "narrower than a scrape" % (path, panel.get("title")))
                for target in bars:
                    checked += 1
                    windows = re.findall(r"\[([^\]]+)\]", target.get("expr", ""))
                    self.assertTrue(all(w == "$__interval" for w in windows),
                                    "%s panel %r draws a sliding window as bars, so one event "
                                    "fills every bar that window overlaps: %s"
                                    % (path, panel.get("title"), target.get("expr")))
        self.assertTrue(checked, "no bar series found -- the detection above has gone blind")

    def test_a_spike_gauge_is_read_as_its_worst_sample_per_step(self):
        panels = [p for _, d in dashboards() for p in query_panels(d)]
        for gauge in self.SPIKE_GAUGES:
            reading = [t.get("expr", "") for p in panels for t in p.get("targets", [])
                       if gauge in t.get("expr", "")]
            self.assertTrue(reading, "no panel reads %s" % gauge)
            for expr in reading:
                self.assertRegex(expr, r"max_over_time\(\s*%s(\{[^}]*\})?\[\$__interval\]\)" % gauge,
                                 "%s is read raw, so a one-scrape peak shows or vanishes with the zoom: %s"
                                 % (gauge, expr))

    def test_every_interval_window_holds_enough_samples_at_any_zoom(self):
        scrape = longest_scrape_interval()
        checked = 0
        for path, document in dashboards():
            for panel in query_panels(document):
                for target in panel.get("targets", []):
                    expr = target.get("expr", "") or ""
                    for function in re.findall(r"(\w+)\s*\((?:[^()\[]|\([^()]*\))*\[\$__interval\]", expr):
                        checked += 1
                        needed = scrape * (2 if function in self.TWO_SAMPLE_FUNCTIONS else 1)
                        self.assertGreaterEqual(
                            seconds(panel.get("interval")), needed,
                            "%s panel %r reads %s(...[$__interval]) with a minimum interval of %r; "
                            "under %ds a short zoom leaves windows with too few samples"
                            % (path, panel.get("title"), function, panel.get("interval"), needed))
        self.assertTrue(checked, "no $__interval window found -- the detection above has gone blind")


class CodeQualityBoard(unittest.TestCase):
    """apps/code-quality.json (scripts/ci/quality_metrics.py's series): a language row repeats for every language, and
    one with no row of a kind -- Scala has no design-rule effect rows, its effects are project/Coupling.scala's -- must
    say so, not draw the "No data" that reads as a broken panel."""

    def test_a_kind_one_language_never_has_says_so(self):
        document = dict(dashboards())["apps/code-quality.json"]
        effects = [p for p in query_panels(document) if any('measure=~"effect-.*"' in t.get("expr", "") for t in p.get("targets", []))]
        self.assertTrue(effects, "no effects panel found")
        for panel in effects:
            self.assertIn("Scala", panel["fieldConfig"]["defaults"].get("noValue", ""), panel["title"])


class TelegramMessagesArePlainText(unittest.TestCase):
    """Every Telegram receiver, Grafana's and Alertmanager's, sends with entity parsing OFF.

    Both default to HTML, and Telegram answers a message holding anything it reads as a malformed
    tag with `400 Bad Request` -- the alert is dropped at delivery with one log line. Grafana's
    "Worker crash-looping" never reached Telegram once in September 2026 (14 failures, 09-06 to
    09-30), because its description says `kubectl -n kinowo describe pod <pod>`; DatasourceError
    failed the same way on 09-04. Alertmanager's receivers were already plain text for that reason;
    Grafana's contact point was not. The two schemas spell "off" differently: Alertmanager takes an
    empty string, Grafana the word `None`.
    """

    def test_grafana_telegram_receivers_parse_nothing(self):
        text = open(os.path.join(MONITORING_FILES, "grafana-contactpoints.yaml")).read()
        receivers = re.findall(r"type: telegram\n(.*?)(?=\n\s*- uid:|\n\S|\Z)", text, re.S)
        self.assertTrue(receivers, "no Telegram receiver found in grafana-contactpoints.yaml")
        for receiver in receivers:
            self.assertRegex(receiver, r"\n\s+parse_mode: None\n",
                             "a Grafana Telegram receiver without `parse_mode: None` sends HTML")

    def test_alertmanager_telegram_receivers_parse_nothing(self):
        text = open(os.path.join(MONITORING_FILES, "alertmanager.yaml")).read()
        configs = re.findall(r"telegram_configs:\n(.*?)(?=\n  - name:|\Z)", text, re.S)
        self.assertTrue(configs, "no telegram_configs found in alertmanager.yaml")
        for config in configs:
            self.assertIn('parse_mode: ""', config)


if __name__ == "__main__":
    unittest.main(verbosity=2)
