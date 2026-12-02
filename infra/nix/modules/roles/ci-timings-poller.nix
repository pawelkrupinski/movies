# THE CI TIMINGS POLLER: every completed GitHub Actions run's job and step times, pushed into this host's Prometheus
# for the "CI — build timings" board, from a timer here rather than a run in Actions (the owner, 2026-12-01: "it
# clutters the actions" -- .github/workflows/report-timings.yml started one extra run per run). Every few minutes a
# oneshot lists the runs completed since its checkpoint and reports the oldest few (scripts/ci/timings_poller.py: the
# pass, the checkpoint, why a run reported twice is harmless; infra/nix/files/ci_timings_poller_host.py: the token).
# After each Main run on main it also pushes that commit's code-quality series (scripts/ci/quality_metrics.py), read
# from blobless clones of movies and agentctl kept in its state directory.
#
# LOCAL PUSH: straight into Prometheus's OTLP receiver on the private address (prometheus.nix's
# --web.enable-otlp-receiver), no token; the public token-gated path (hosts/monitoring-1/public-proxy.nix) stays for
# by-hand pushes.
#
# THE CREDENTIAL is the kinowo-lander GitHub App's key -- the one scheduled dispatch already holds
# (roles/scheduled-dispatch.nix: sops `scheduled-dispatch/github-app-key`; the App has Actions read) -- handed to a
# DynamicUser service with LoadCredential and read from systemd's credentials directory (%d), never argv or the store.
#
# IT NEVER FAILS THE UNIT: an error is a journal line (`ci-timings-poller: ...` in VictoriaLogs) and the poller's own
# gauges (kinowo_ci_timings_poller_*, on the same board): a stopped last-pass timestamp or a rising lag.
#
# THE CODE IS THE CLOSURE'S: the poller's sources (scripts/ci, scripts/lib) and the workflow files it reads each job's
# `timeout-minutes` from (.github/workflows) are copied in from the flake's repository, so a change to them reaches this
# host with the next staged closure (staging runs on infra/** pushes: hours at most).
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.ciTimingsPoller;
  root = ../../../..;
  source = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions [
      (root + "/scripts/ci")
      (root + "/scripts/lib")
      (root + "/scripts/shell_py_progress.py")
      (root + "/.github/workflows")
      ../../files/ci_timings_poller_host.py
      ../../files/scheduled_dispatch_parts
    ];
  };
  stateDirectory = "ci-timings-poller";
in
{
  options.fleet.ciTimingsPoller = {
    enable = lib.mkEnableOption "the CI timings poller (completed runs' timings -> this host's Prometheus)";
    repository = lib.mkOption {
      type = lib.types.str;
      default = config.fleet.scheduledDispatch.repository;
      defaultText = "config.fleet.scheduledDispatch.repository";
      description = "The repository whose runs are reported.";
    };
    otlpEndpoint = lib.mkOption {
      type = lib.types.str;
      default = "http://${config.fleet.prometheus.listenAddress}:9090/api/v1/otlp/v1/metrics";
      defaultText = "http://<fleet.prometheus.listenAddress>:9090/api/v1/otlp/v1/metrics";
      description = "Prometheus's OTLP receiver.";
    };
    limit = lib.mkOption {
      type = lib.types.int;
      default = 12;
      description = "Runs reported per pass at most (a backlog drains over several passes).";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [{
      assertion = config.fleet.scheduledDispatch.enable;
      message = "fleet.ciTimingsPoller reads scheduled dispatch's GitHub App key: enable fleet.scheduledDispatch too.";
    }];

    systemd.services.ci-timings-poller = {
      description = "Report completed GitHub Actions runs' timings to Prometheus";
      after = [ "network-online.target" "prometheus.service" ];
      wants = [ "network-online.target" ];
      path = [ pkgs.gh pkgs.git pkgs.openssl ];
      environment = {
        HOME = "/var/lib/${stateDirectory}";
        # completed runs' cached jobs and metrics: per pass, gone with the private /tmp
        CI_TIMINGS_CACHE = "/tmp/ci-timings";
        GH_NO_UPDATE_NOTIFIER = "1";
        GH_PROMPT_DISABLED = "1";
      };
      serviceConfig = {
        Type = "oneshot";
        ExecStart = lib.escapeShellArgs [
          "${pkgs.python3}/bin/python3" "-B" "${source}/infra/nix/files/ci_timings_poller_host.py"
          "--app-id" config.fleet.scheduledDispatch.appId
          "--key-file" "%d/github-app-key"
          "--repo" cfg.repository
          "--"
          "--state" "/var/lib/${stateDirectory}"
          "--otlp-endpoint" cfg.otlpEndpoint
          "--limit" (toString cfg.limit)
        ];
        LoadCredential = "github-app-key:${config.sops.secrets."scheduled-dispatch/github-app-key".path}";
        StateDirectory = stateDirectory;
        TimeoutStartSec = "30min";
        DynamicUser = true;
        NoNewPrivileges = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [ "AF_INET" "AF_INET6" "AF_UNIX" ];
        # A pass is background work beside Prometheus on a two-core box.
        CPUWeight = 20;
        Nice = 10;
      };
    };

    systemd.timers.ci-timings-poller = {
      description = "Report completed GitHub Actions runs' timings to Prometheus";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        # the first pass a minute after the timer starts (a switch that adds it, or a boot), then 3 min after each
        OnActiveSec = "1min";
        OnUnitInactiveSec = "3min";
      };
    };

    fleet.autoApply.restartableUnits = [
      "ci-timings-poller.service"
      "ci-timings-poller.timer"
    ];
  };
}
