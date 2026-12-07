# The scrape-target documents and the rule-file list, split out of prometheus.nix by concept.
{ cfg, lib }:

let
  # THE NODE TARGETS, GENERATED FROM AN OPTION RATHER THAN WRITTEN INTO THE YAML.
  #
  # Hetzner Cloud service discovery would be the other way to do this (it is what the bitcashier
  # fleet uses, with an API token). Three machines do not justify it: SD buys you the machines you
  # forgot to declare, and on a fleet this size the flake already knows all of them. What it WOULD
  # buy is discovering a machine somebody created outside Terraform -- which on this fleet should
  # not happen and, if it does, is a bigger problem than a missing scrape target.
  #
  # WRITTEN WITH toJSON BECAUSE JSON IS VALID YAML. Hand-rendering a YAML list out of an option is
  # one indentation mistake away from a job Prometheus reads as something else, and this file is
  # generated rather than reviewed by eye.
  nodeTargetsYaml = builtins.toJSON {
    scrape_configs = lib.optional (cfg.nodeTargets != [ ]) {
      job_name = "node";
      static_configs = map
        (t: {
          targets = [ "${t.address}:${toString t.port}" ];
          labels = { inherit (t) host role; };
        })
        cfg.nodeTargets;
    };
  };

  # THE TWO EXPORTERS THAT ARE NOT node_exporter, EACH IN ITS OWN scrape.d FILE.
  #
  # WRITTEN LIKE `nodeTargetsYaml` ABOVE -- toJSON, one job per file, `lib.optional` so an empty
  # list produces an empty `scrape_configs` rather than a half-written document the glob would
  # still match. The alternative was two more `@PLACEHOLDER@` jobs inside
  # files/monitoring/prometheus.yaml; this way "not deployed" is an empty list rather than a job
  # pointed at nothing.
  #
  # WHY EACH GETS A JOB OF ITS OWN RATHER THAN JOINING THE `node` JOB: the `node` job's targets all
  # speak the same metric namespace and share `TargetDown`'s "job is a machine" reading. These two
  # do not -- one describes a database process and one describes a whole Kubernetes cluster -- and
  # a rule that says `job="node"` should keep meaning "a machine in this fleet".
  mongodbTargetsYaml = builtins.toJSON {
    scrape_configs = lib.optional (cfg.mongodbExporterTargets != [ ]) {
      job_name = "mongodb";
      # THIRTY SECONDS AND A TWENTY-SECOND TIMEOUT, against the global 15s/10s. Every scrape of
      # this exporter runs `getDiagnosticData` and `replSetGetStatus` against a live mongod on a
      # 2-core box that is also serving the application. Under the global 10s timeout a busy
      # moment turns the target red, `TargetDown` pages, and the page reads as "the database is
      # unreachable" when the database was merely busy. Nothing this exporter publishes changes
      # meaningfully inside thirty seconds.
      scrape_interval = "30s";
      scrape_timeout = "20s";
      static_configs = map
        (t: {
          targets = [ "${t.address}:${toString t.port}" ];
          labels = { inherit (t) host role; };
        })
        cfg.mongodbExporterTargets;
    };
  };

  kubeStateMetricsYaml = builtins.toJSON {
    scrape_configs = lib.optional (cfg.kubeStateMetricsTargets != [ ]) {
      job_name = "kube-state-metrics";
      # NO `host` OR `role` LABEL, DELIBERATELY, AND IT IS THE ONE INTERESTING THING ABOUT THIS JOB.
      # The address scraped is a NodePort on whichever node answers, but the SERIES describe the
      # whole cluster -- every node, every pod, wherever it runs. A `host` label here would be
      # true of the scrape and false of the data, and the first rule written against it would
      # quietly be about the wrong machine. The series carry their own `node`, `namespace` and
      # `pod` labels; use those.
      static_configs = map (t: { targets = [ t ]; }) cfg.kubeStateMetricsTargets;
    };
  };

  # FLUX, WHICH IS NOW THE DEPLOY PATH AND THEREFORE HAS TO BE WATCHED LIKE ONE.
  #
  # Four controllers have to agree for a commit to reach production, and any of them can stop
  # WITHOUT ANYTHING GOING RED -- a custom resource turning `Ready=False` is not an event anybody
  # sees. That is survivable while `kubectl set image` is the real deploy and Flux only reconciles
  # config; it stops being survivable the moment Flux owns the rollout, which is why this job
  # landed before that switch rather than after it.
  #
  # A `controller` LABEL, UNLIKE kube-state-metrics ABOVE. The distinction is whether the label is
  # true of the DATA or only of the connection: kube-state-metrics describes the whole cluster from
  # whichever node answers, so a per-target label there would lie. These series are each
  # controller's own reconciliation counters, so naming the controller is the one label that makes
  # an alert able to say WHICH half of the deploy path stopped.
  fluxYaml = builtins.toJSON {
    scrape_configs = lib.optional (cfg.fluxTargets != [ ]) {
      job_name = "flux";
      static_configs = map (t: {
        targets = [ t.address ];
        labels = { inherit (t) controller; };
      }) cfg.fluxTargets;
    };
  };

  # THE CLUSTER'S DNS, WHICH EVERY POD'S OUTBOUND CALL STARTS WITH. CoreDNS forwards every name
  # outside cluster.local to the node's upstream resolvers; on 2026-11-05 Hetzner's timed out on the
  # names cyber_folks serves and ~42 Polish cinema hosts failed for 29 hours while CoreDNS logged
  # `i/o timeout` to its upstream and nothing read it. Its own counters say how many of the queries
  # it forwarded came back as SERVFAIL, which is the question k3s.rules' `coredns` group asks.
  #
  # NO `host` LABEL, for kube-state-metrics' reason above: the series describe the cluster's
  # resolver wherever its pod is scheduled, not the machine that answers the scrape.
  corednsYaml = builtins.toJSON {
    scrape_configs = lib.optional (cfg.corednsTargets != [ ]) {
      job_name = "coredns";
      static_configs = map (t: { targets = [ t ]; }) cfg.corednsTargets;
    };
  };

  # A RULE FILE HAS TO BE IN TWO PLACES: this list, which INSTALLS it into /etc, and the
  # `rule_files` list in files/monitoring/prometheus.yaml, which LOADS it. Present in one and
  # absent from the other, it is either a file nothing reads (silent -- the alerts simply never
  # fire) or a path Prometheus cannot find (loud -- it refuses to start). The silent half is the
  # dangerous one, so infra/test/test_alert_rules.sh compares the three lists -- the files on disk,
  # this list, and prometheus.yaml's `rule_files` -- and fails if any name is missing from one of
  # them. It was written after jvm-heap.rules shipped installed-but-never-loaded: promtool passed
  # against the file, Prometheus reloaded clean, and the alert simply did not exist.
  #
  # ALPHABETICAL, matching the order in prometheus.yaml's `rule_files`, so the two lists can be
  # compared by eye without sorting one of them in your head. The comparison is the only check
  # there is until the guard script exists.
  ruleNames = [
    # ARE THE APPLICATIONS LOGGING ERRORS AT A RATE THAT HOLDS. ERROR is a failure someone must act on (CLAUDE.md, Log
    # levels); the in-process counter of ERROR lines, alerted per app and country. Alphabetically first.
    "app-errors"
    # IS EVERY APPLICATION METRIC AN ALERT READS STILL PUBLISHED. GENERATED (infra/test/app_metrics_absent.py) from
    # the alerts below: one AppMetricAbsent per worker/web family they read, firing while the tier is up and the
    # family is gone -- every family exists from boot, so an alert over a missing one is blind, never quiet.
    "app-metrics-absent"
    # IS A WHOLE SCRAPER CLIENT QUIETLY RUNNING ON FALLBACK. Added after the 2026-09-17 incident:
    # all 87 UK Cineworld venues broke at once when the site relaunched, and every one failed over
    # to its per-venue aggregator fallback individually -- no cinema bar went red, nothing paged,
    # found a day later by a human reading /uptime by hand.
    "chain-fallback"
    # HAS A BUILD GOT SLOWER, OR NEAR ITS CEILING. CI's own build timings, after 4b2e9cb04 took the convergence takes
    # rows past their 55-minute timeout and the first word of it was the red run (1641).
    "ci-build-times"
    # IS A LANDING GATE RED ON MAIN. Main, Identity model convergence or the scrape recording's verify red for two
    # hours: every production push then needs a Fixes-Red trailer, read off the timings CI pushes over OTLP.
    "ci-gates"
    # IS EVERY CINEMA STILL BEING SCRAPED. The application's own roster-freshness census, and the
    # only file here that watches the product rather than the machines it runs on. Its failure is
    # the silent kind: a cinema nobody scrapes emits no series at all, so every traffic counter
    # stays clean while the roster goes dark.
    "cinema-scrape"
    # DOES TMDB OR OMDB STILL TAKE OUR KEY. 401s and no success for an hour: ratings and new matches stop quietly.
    "enrichment-keys"
    "filesystem-capacity"
    # IS THE DEPLOY PATH STILL RUNNING. Flux owns the rollout now, and its failure mode is not an
    # outage -- it is the cluster serving the last image it received while every CI run stays
    # green. Added as a CONDITION of retiring `kubectl set image`, not as a follow-up to it:
    # trading a red CI job for an unwatched NotReady condition would have been a downgrade.
    "flux"
    # THE HOSTS THEMSELVES -- memory, OOM, CPU, failed units, read-only filesystems. NEW at the
    # post-migration audit: on Fly the host was somebody else's problem, and nothing had replaced
    # the host agent's view with one of these three machines.
    "host-health"
    # IS THE AGREEMENT STAGE KEEPING UP, AND AS CHEAP AS IT WAS. A backfill left incomplete for 6h, the agreement
    # phase's hourly median at twice its week, and staging events dropped.
    "identity-agreement"
    # DID THE SITE STOP KNOWING WHICH FILM A LISTING IS. A burst of published listings whose TMDB
    # film the identity projection lost or changed -- the live half of the identity takes check CI
    # runs on code. Alphabetically after host-health and before jvm-heap.
    "identity-matching"
    # THE SAME QUESTION, PER FILM, PER BUILD AND PER LISTING, below identity-matching's country-wide
    # shares: gauges roles/identity-regressions.nix publishes from the take-change log. Added after DE
    # "Der kleine Prinz" (16) and PL Peppa (123) went unnoticed for a day each in 2026-10.
    "identity-regressions"
    # IS ANY JVM ABOUT TO RUN OUT OF HEAP. Added after web-us OOMed on 2026-09-03 while a merged,
    # green, `deployed-web`-tagged heap raise sat unapplied: the CI deploy rolls images only, so a
    # JAVA_OPTS change never reaches the cluster on its own and nothing anywhere went red.
    "jvm-heap"
    # The k3s units, watched through node_exporter's systemd collector. There is no
    # kube-state-metrics on this fleet, so node conditions and workloads are NOT covered; the file
    # says so at length rather than writing rules against series nothing produces.
    "k3s"
    # THE LOGS' OWN RATES: WARN lines per app and Caddy 502s per host, gauges roles/log-rates.nix publishes from
    # VictoriaLogs. Added after worker-uk logged 15,763 WARNs in a day (2026-12-02) with nothing alerting.
    "log-rates"
    "mongodb"
    # DID THE APPLICATION'S MONGO WRITES LAND, AND MAY IT WRITE AT ALL. Writes throwing per collection (the NUL receipt
    # keys, 260904c36) and "not authorized on <db>" (a missing per-database grant), counted by the apps themselves.
    "mongodb-app"
    "monitoring-self"
    # Whether the fleet is still deploying itself. The failure this covers is completely silent:
    # an applier that has stopped leaves every service running and every other alert green.
    "nixos-deploy"
    # IS EVERY CARD STILL DRAWING A POSTER. Added after 2026-10-21, when every kinoheld poster in
    # Germany rendered as "no poster" for want of an https:// and nothing alerted: the image is the
    # visitor's browser's fetch from weserv, so no request of ours failed. Synthetic poster probes
    # from outside, and the web's own count of whose poster each served film draws.
    "posters"
    # CAN THE READ MODEL'S PROJECTION RATE STILL BE EXPLAINED. The projector is fed by two change
    # streams and only one of them was counted, so a 40x climb on 2026-09-04 sat against a flat
    # "projection trigger" line and could not be attributed for an evening. Alphabetically after
    # nixos-deploy and before web-errors.
    "read-model-projection"
    # IS THE DECODO RESIDENTIAL PROXY SERVING. Ported from
    # Grafana (which has no email receiver) after the 2026-09-10 Decodo account-wide 503 outage
    # took UK's Cineworld/Odeon scrapes down with no working fallback at all -- fixed the same day
    # alongside this rule. Alphabetically after read-model-projection and before web-errors.
    "residential-proxy"
    # WHAT MUST STAY TRUE OF THE OUTPUT, whatever produced it: a city served as much as its corpus
    # has, venues not going quiet day after day, stored cards equal to a fresh projection, share-
    # card pointers that resolve on disk -- the questions no mechanism panel answers.
    "runtime-invariants"
    # IS EVERY PERIODIC LOOP STILL RUNNING. Each worker and web loop publishes when it last completed
    # a run and how often it means to; one rule holds every loop to a few of its own periods. What
    # the user chose over Sentry cron check-ins (docs/proposals/2026-10-23-dependency-and-flag-audit.md).
    "scheduled-ticks"
    # ARE THE FILM SHARE CARDS WITHIN THEIR DISK BUDGET, and are their poster upstreams answering.
    # The worker renders the cards (and caches posters) onto k3s-worker-1's disk under one budget.
    "share-cards"
    # IS THE SITE ANSWERING FROM OUTSIDE. blackbox_exporter's verdicts on the public URLs, fetched
    # through Cloudflare (roles/synthetic-probes.nix) -- the one view no pod metric can give,
    # because the failures it catches are requests that never reach a pod.
    "synthetic-probes"
    # IS THE SITE ANSWERING. Every other file here watches a machine or a process, all of which can
    # be green while the web tier serves a 500 to every visitor. Added after the "Error share" panel
    # spent an afternoon at 25% with nothing failing -- the file explains why the 4xx half of that
    # panel cannot be alerted on, so that nobody adds the obvious rule and gets paged for a working
    # site.
    "web-errors"
    # IS THE WEB TIER STILL FAST. Per-ROUTE, because the tier-wide quantile is noisier on 2-3 req/s
    # than the regression it would have to see: on 2026-09-04 one route at a 2s p95 owned ~70% of
    # the tier's request-seconds while error share, heap and restarts all stayed green.
    "web-latency"
    # HOW MANY BYTES A PAGE HANDS THE VISITOR, which the latency rules cannot see: they stop at the
    # response header, so a page answering in 50 ms and then shipping 1.66 MB reads perfectly
    # healthy. Four city listings were over a megabyte gzipped when this was written.
    "web-page-weight"
    # IS THE WORKER PIPELINE MOVING. Replaces a Grafana rule that fired on queue DEPTH and had
    # therefore been firing continuously -- the US worker's median waiting depth is 3x the
    # threshold it used. Depth is not the signal; the slope and the claim rate are.
    "worker-pipeline"
  ];
in
{
  inherit nodeTargetsYaml mongodbTargetsYaml kubeStateMetricsYaml fluxYaml corednsYaml ruleNames;
}
