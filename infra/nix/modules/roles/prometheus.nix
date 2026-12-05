# Prometheus and Alertmanager -- this fleet's alarm, on the same box as its k3s control plane.
#
# WHAT IT WATCHES, AND WHAT WATCHES IT. Three node_exporters over the private network (mongo-1,
# this host, k3s-worker-1); two exporters that speak for something the host cannot -- mongodb_exporter
# on mongo-1 for what mongod thinks it is, and kube-state-metrics through a NodePort for what the
# k3s cluster thinks it is; its own three processes; and the application pods themselves, over
# their NodePorts. WHAT WATCHES THIS HOST FROM OUTSIDE is the dead-man's switch: Alertmanager's own
# delivery path is exercised by an always-firing rule (see monitoring-self.rules), delivered daily
# to Telegram and -- once `deadMansSwitch.enable` is on -- every five minutes to an external check
# that alerts on its own when the posts stop, which is the only way a dead monitoring-1 is noticed
# by anything but a person missing a message.
#
# ------------------------------------------------------------------------------------------------
# WHY THIS PROCESS OUTRANKS ITS NEIGHBOUR
# ------------------------------------------------------------------------------------------------
#
# monitoring-1 is a cx23 running Prometheus, Alertmanager, Grafana AND a k3s server. That is a
# deliberate density decision for a small fleet, and it has one consequence worth being explicit
# about: when the box is starved, the thing that must keep working is the thing that RECORDS the
# starvation. A monitoring stack that stops scraping at the exact moment its neighbour goes wrong
# leaves a hole in the history precisely where the evidence would have been, and "the graph just
# stops" is the least useful shape an incident can have.
#
# So both units below carry `CPUWeight` well above the systemd default of 100, and an I/O class
# above k3s's. k3s-server.nix states the other side of the same decision on its own unit, so that
# neither file is the only place the ordering is written down. This is not a guarantee -- CPUWeight
# is a proportional share under contention, not a reservation -- and it does nothing about memory
# pressure, where the OOM killer takes the largest process regardless of weight.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.prometheus;

  # SUBSTITUTE QUIETLY, THEN REFUSE ANY PLACEHOLDER THAT SURVIVED. Taken from the bitcashier
  # prometheus role, including the reasoning for why the OUTPUT is checked rather than the input:
  # asserting that a pattern was present in the source fails on files that legitimately contain
  # none (most of the rule files name no address at all), whereas asserting that no `@TOKEN@`
  # remains in the result catches both a placeholder that stopped matching and one somebody adds
  # later and forgets to render. An unsubstituted `@LISTEN_ADDRESS@` would otherwise reach
  # Prometheus as a literal hostname, and a scrape of a host that does not resolve is a target
  # that is simply down -- which reads as a machine problem.
  #
  # THE DEAD-MAN'S SWITCH BLOCK is cut out of alertmanager.yaml (between its BEGIN/END markers)
  # while `deadMansSwitch.enable` is off, rather than rendered against a secret that does not exist
  # yet -- a webhook with no URL file fails every send and pages `AlertmanagerNotificationsFailing`.
  # Files without the markers pass through the `sed` untouched.
  render = name: src: pkgs.runCommand name { } ''
    ${if cfg.deadMansSwitch.enable
      then "cp ${src} source"
      else "sed '/# BEGIN dead-mans-switch/,/# END dead-mans-switch/d' ${src} > source"}
    substitute source $out \
      --replace-quiet '@LISTEN_ADDRESS@' '${cfg.listenAddress}' \
      --replace-quiet '@GRAFANA_PORT@' '${toString cfg.grafanaPort}' \
      --replace-quiet '@TELEGRAM_BOT_TOKEN_FILE@' '${cfg.telegramBotTokenFile}' \
      --replace-quiet '@SMTP_SMARTHOST@' '${cfg.smtpSmarthost}' \
      --replace-quiet '@SMTP_USERNAME@' '${cfg.smtpUsername}' \
      --replace-quiet '@SMTP_PASSWORD_FILE@' '${cfg.smtpPasswordFile}' \
      --replace-quiet '@ALERT_EMAIL_FROM@' '${cfg.alertEmailFrom}' \
      --replace-quiet '@ALERT_EMAIL_TO@' '${cfg.alertEmailTo}' ${lib.optionalString cfg.deadMansSwitch.enable
        "--replace-quiet '@DEAD_MANS_SWITCH_URL_FILE@' '${cfg.deadMansSwitch.pingUrlFile}'"}
    if grep -nE '@[A-Z0-9_]+@' $out; then
      echo "render: ${name} still carries an unsubstituted placeholder (above)." >&2
      exit 1
    fi
  '';

  promtool = "${lib.getOutput "cli" cfg.package}/bin/promtool";

  # A RULE FILE THAT DOES NOT PARSE NEVER REACHES THE HOST. A rule edit RELOADS Prometheus (see
  # `reloadTriggers` below), and a reload that fails keeps the old rules running -- so the build
  # refuses the file first, with the promtool the host runs. infra/test/test_alert_rules.sh runs
  # the same check (and the rules' unit tests) before a push; this one holds for any closure built.
  renderRules = name: src: pkgs.runCommand name { } ''
    ${promtool} check rules ${render name src}
    cp ${render name src} $out
  '';

  # prometheus.service's ExecReload: promtool first, then SIGHUP, then wait for Prometheus's own
  # verdict, exiting non-zero on any refusal (files/prometheus-reload.sh says why each step).
  reloadPrometheus = pkgs.writeShellApplication {
    name = "prometheus-reload";
    runtimeInputs = [ pkgs.coreutils pkgs.curl pkgs.gawk ];
    text = builtins.readFile ../../files/prometheus-reload.sh;
  };

  inherit (import ./prometheus-targets.nix { inherit cfg lib; })
    nodeTargetsYaml mongodbTargetsYaml kubeStateMetricsYaml fluxYaml corednsYaml ruleNames;
in
{
  imports = [ ./prometheus-options.nix ];

  config = lib.mkIf cfg.enable {
    # CREATE THE DIRECTORIES ON THE VOLUME. Neither service does this for itself and `StateDirectory=`
    # cannot help: it creates /var/lib/<name>, whereas these live at a NESTED path on a SEPARATE
    # MOUNT, which systemd will not create on the unit's behalf.
    #
    # WITHOUT THESE, PROMETHEUS DOES NOT FAIL IN A WAY THAT NAMES THE PROBLEM. Its sandbox tries to
    # bind-mount a directory that is not there and the unit dies at `status=226/NAMESPACE` with
    # "Failed to set up mount namespacing", which reads as a systemd hardening fault rather than a
    # missing folder. Hit on monitoring-1's first deploy, 2026-08-29, on a freshly formatted volume
    # whose only content was lost+found.
    #
    # A RULE EDIT RELOADS prometheus.service (`reloadTriggers` below), and an unattended switch
    # applies it -- set here, in the role, the way public-proxy.nix sets caddy's. THE SENTENCE
    # WRITTEN OUT: a reload at an arbitrary moment costs no scrape and no alert state, and a refused
    # one fails the switch (ExecReload). A restart is still a host's own `restartableUnits` call.
    fleet.autoApply.reloadableUnits = [ "prometheus.service" ];

    # The TSDB is 0750 prometheus:prometheus, readable by the group's only other member, the block-export
    # pull account (prometheus-block-export.nix, which asserts this rule); the alert silences stay 0700. Nothing
    # else on the box reads either, which on this host includes a k3s control plane and whatever it runs.
    systemd.tmpfiles.rules = [
      "d ${cfg.dataDir} 0750 prometheus prometheus -"
      "d ${cfg.alertmanagerDataDir} 0700 alertmanager alertmanager -"
    ];

    assertions = [
      {
        assertion = !config.fleet.grafana.enable || cfg.grafanaPort == config.fleet.grafana.port;
        message = ''
          fleet.prometheus.grafanaPort (${toString cfg.grafanaPort}) does not match
          fleet.grafana.port (${toString config.fleet.grafana.port}). Prometheus would scrape a
          closed port and the `grafana` target would sit down -- which is indistinguishable from
          Grafana being down, on the one host where that distinction matters.
        '';
      }
    ];

    # OWNED BY THE PROCESS THAT READS IT, 0400. Alertmanager reads the bot token at send time
    # (`bot_token_file`) -- it is never interpolated into a config file, so it never reaches the
    # store, and a file the wrong process owns fails at the moment it is needed rather than at
    # start. A `prometheus/fly-token` sat beside it, read at scrape time by the Fly federation job,
    # until both went on 2026-09-04.
    # restartUnits on every secret: sops-nix writes a changed value to /run/secrets and nothing re-reads
    # it until the service restarts, so a rotation "deployed" with no restart changes nothing (found
    # 2026-10-09 on oauth2-proxy, running on September values). Restarts only when the VALUE changes.
    sops.secrets."alertmanager/telegram-bot-token" = { owner = "alertmanager"; mode = "0400"; restartUnits = [ "alertmanager.service" ]; };
    # Same shape, same reason, for the SMTP relay's API key: owned by the process that reads it,
    # read at send time, never interpolated into a config file.
    sops.secrets."alertmanager/smtp-password" = { owner = "alertmanager"; mode = "0400"; restartUnits = [ "alertmanager.service" ]; };
    # The dead-man's switch ping URL is a credential too (whoever holds it can keep the check
    # green), so it gets the same treatment -- declared only when the switch is on, because sops-nix
    # fails activation on a key the file does not have.
    sops.secrets."alertmanager/dead-mans-switch-url" = lib.mkIf cfg.deadMansSwitch.enable
      { owner = "alertmanager"; mode = "0400"; restartUnits = [ "alertmanager.service" ]; };

    users.users.prometheus = { isSystemUser = true; group = "prometheus"; description = "Prometheus"; };
    users.groups.prometheus = { };
    users.users.alertmanager = { isSystemUser = true; group = "alertmanager"; description = "Alertmanager"; };
    users.groups.alertmanager = { };

    # THE PATHS ARE /etc/prometheus AND /etc/alertmanager, not store paths, and that is a choice
    # about the people reading them rather than about Nix. Every runbook and every alert annotation
    # that says "check /etc/prometheus/rules" is read by somebody at an unsociable hour while the
    # thing it describes is misbehaving; a store hash in that sentence would be correct and useless.
    environment.etc = {
      "prometheus/prometheus.yaml".source = render "prometheus.yaml" ../../files/monitoring/prometheus.yaml;
      "alertmanager/alertmanager.yaml".source = render "alertmanager.yaml" ../../files/monitoring/alertmanager.yaml;
      "prometheus/scrape.d/node-targets.yaml".text = nodeTargetsYaml;
      "prometheus/scrape.d/mongodb-targets.yaml".text = mongodbTargetsYaml;
      "prometheus/scrape.d/kube-state-metrics-targets.yaml".text = kubeStateMetricsYaml;
      "prometheus/scrape.d/flux-targets.yaml".text = fluxYaml;
      "prometheus/scrape.d/coredns-targets.yaml".text = corednsYaml;

      # THE APPLICATION'S OWN METRICS. Every tier of every country, reached by NodePort over the
      # private subnet, needing no credential anyone can revoke. A `scrape-fly.yaml` sat beside
      # this behind a `scrapeFly` flag, federating Fly's managed Prometheus; it was never turned on
      # -- an org-wide token must not sit on the host that also runs the k3s control plane, and the
      # read-only ones were revoked -- and it went on 2026-09-04 with the platform.
      "prometheus/scrape.d/kinowo-apps.yaml".source =
        render "kinowo-apps.yaml" ../../files/monitoring/scrape-kinowo-apps.yaml;
    } // lib.listToAttrs (map
      (n: lib.nameValuePair "prometheus/rules/${n}.rules" {
        source = renderRules "${n}.rules" (../../files/monitoring/rules + "/${n}.rules");
      })
      ruleNames);

    systemd.services.prometheus = {
      description = "Prometheus";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      unitConfig.RequiresMountsFor = builtins.dirOf cfg.dataDir;

      # WITHOUT THIS, A CONFIG CHANGE IS WRITTEN AND NEVER READ, and every signal says otherwise.
      # These files are in `environment.etc`, so activation replaces them -- but the UNIT is
      # unchanged, systemd restarts nothing, and Prometheus goes on serving the config it parsed at
      # its last start while the closure hash advances and the host reports itself current. The
      # bitcashier fleet measured exactly this: a scrape target correct on disk and absent from
      # /api/v1/targets until a restart. A new alert rule that never loads is silent in precisely
      # the way an unloaded rule file is.
      #
      # THE CONFIGURATION AND SCRAPE FILES RESTART; THE RULE FILES RELOAD (the owner, 2026-11-18).
      # A restart is not free: a scrape gap, a WAL replay, every `for:` timer and alert state reset,
      # and at 16:49Z 2026-11-17 a discarded m-mapped chunk set the WAL had to recover -- three of
      # them on 2026-11-18 for rule edits alone, comments included. A rule edit needs none of that:
      # SIGHUP re-reads the rule files in place and keeps each unchanged alert's pending/firing
      # state. prometheus.yaml (which also lists `rule_files`, so ADDING a rule file restarts),
      # the scrape files, the flags and the binary still restart, as before.
      #
      # A RULE FILE THAT DOES NOT PARSE IS REFUSED TWICE, never reloaded silently: `renderRules`
      # fails the build, and ExecReload (files/prometheus-reload.sh) runs promtool again and then
      # waits for Prometheus's own `prometheus_config_last_reload_successful`, exiting non-zero --
      # which makes switch-to-configuration fail -- unless the new rules were taken.
      reloadTriggers = map (n: config.environment.etc."prometheus/rules/${n}.rules".source) ruleNames;
      restartTriggers = [
        config.environment.etc."prometheus/prometheus.yaml".source
        config.environment.etc."prometheus/scrape.d/node-targets.yaml".text
        config.environment.etc."prometheus/scrape.d/mongodb-targets.yaml".text
        config.environment.etc."prometheus/scrape.d/kube-state-metrics-targets.yaml".text
        config.environment.etc."prometheus/scrape.d/flux-targets.yaml".text
        config.environment.etc."prometheus/scrape.d/coredns-targets.yaml".text
        config.environment.etc."prometheus/scrape.d/kinowo-apps.yaml".source
      ];

      serviceConfig = {
        User = "prometheus";
        Group = "prometheus";
        Restart = "on-failure";
        RestartSec = 5;
        ExecStart = lib.concatStringsSep " " [
          "${cfg.package}/bin/prometheus"
          "--config.file=/etc/prometheus/prometheus.yaml"
          "--storage.tsdb.path=${cfg.dataDir}"
          "--storage.tsdb.retention.time=${cfg.retention}"
          "--storage.tsdb.retention.size=${cfg.retentionSize}"
          "--web.listen-address=${cfg.listenAddress}:9090"
          # CI's convergence timings arrive as OTLP (roles/public-proxy.nix `tokenGatedRequests`,
          # scripts/ci/convergence_timings.py) -- a write path, but only on the private address; the
          # one public route to it is token-gated by Grafana.
          "--web.enable-otlp-receiver"
          # NOT --web.enable-admin-api, and not --web.enable-lifecycle. The first exposes
          # POST /api/v1/admin/tsdb/delete_series -- a delete button on the only copy of this
          # fleet's metric history, reachable by anything on the private network. The second
          # exposes /-/quit beside the reload it would provide; ExecReload reloads by SIGHUP instead.
        ];
        ExecReload = lib.concatStringsSep " " [
          "${reloadPrometheus}/bin/prometheus-reload"
          promtool
          "/etc/prometheus/prometheus.yaml"
          "$MAINPID"
          "http://${cfg.listenAddress}:9090/metrics"
        ];

        # SEE THE HEADER. This is the process that has to still be recording when its neighbour
        # starves the box. 400 against systemd's default of 100 and k3s's, which k3s-server.nix
        # leaves at the default deliberately and says so.
        CPUWeight = 400;
        IOSchedulingClass = "best-effort";
        # 0 is the highest best-effort priority. NOT the `realtime` class: that one can starve
        # every other reader on the device, including the k3s control plane's etcd, and an alarm
        # that wins by taking down what it is watching has not helped.
        IOSchedulingPriority = 0;

        # Prometheus checkpoints its head block on shutdown; killing it mid-checkpoint costs a WAL
        # replay on the next start.
        KillSignal = "SIGTERM";
        TimeoutStopSec = 600;

        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.dataDir ];
      };
    };

    systemd.services.alertmanager = {
      description = "Alertmanager";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      unitConfig.RequiresMountsFor = builtins.dirOf cfg.alertmanagerDataDir;

      # The same gap as Prometheus's, and it matters more here: this file decides where an alert is
      # DELIVERED. A changed route or receiver that is written and never read means the page goes to
      # the old place, or nowhere, while everything reports the change as applied.
      restartTriggers = [ config.environment.etc."alertmanager/alertmanager.yaml".source ];

      serviceConfig = {
        User = "alertmanager";
        Group = "alertmanager";
        Restart = "on-failure";
        RestartSec = 5;
        ExecStart = lib.concatStringsSep " " [
          "${cfg.alertmanagerPackage}/bin/alertmanager"
          "--config.file=/etc/alertmanager/alertmanager.yaml"
          "--storage.path=${cfg.alertmanagerDataDir}"
          "--web.external-url=${cfg.externalUrl}"
          "--web.listen-address=${cfg.listenAddress}:9093"
          # NO --cluster.listen-address. A single Alertmanager needs no gossip, and leaving the
          # cluster listener on its default would open a port that only exists to talk to peers
          # this fleet does not have. If a second one is ever added, this line comes back and 9094
          # goes into the firewall list below -- both, or neither: a clustered Alertmanager whose
          # peers cannot reach each other sends every notification twice.
        ];

        # Above k3s, for the reason in the header. Slightly below Prometheus: if only one of the
        # two can run, recording the incident is worth more than the notification about it, and the
        # notification is retried while a scrape gap is permanent.
        CPUWeight = 300;
        IOSchedulingClass = "best-effort";
        IOSchedulingPriority = 1;

        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.alertmanagerDataDir ];
      };
    };

    # NO FIREWALL RULES HERE, BY THIS FLEET'S CONVENTION. `fleet.firewall.monitoring = true;` in the
    # host file opens 9090, 9093 and 3000 on the private interface, and
    # modules/fleet/firewall.nix keeps every port this fleet opens in one readable list. A role
    # that opened its own would be a second, invisible source of the same rule.
    #
    # WHAT IS DELIBERATELY NOT IN THAT LIST is 9094, Alertmanager's cluster port -- there is one
    # Alertmanager and it is not started with a cluster listener (see the ExecStart above). If a
    # second one is ever added, the flag and the port move together.
  };
}
