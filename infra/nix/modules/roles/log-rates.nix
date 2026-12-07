# LOG-DERIVED GAUGES: how often the fleet's logs say something is wrong, for rules/log-rates.rules.
#
# Every five minutes `log-rates publish` asks this host's VictoriaLogs two questions over the last 15 minutes -- WARN lines per
# app, and Caddy's 502s per request host -- and writes them into node_exporter's textfile directory. The script is
# ../../files/log-rates.py; infra/test/test_log_rates.py pins what it counts. Why it exists: a 14-day triage (2026-12-07) found
# a 15,763-WARN day on worker-uk and a registry that answered 502, both only by reading logs; the workers log every failure at
# WARN, so no error-rate rule could see the first. Same shape as roles/identity-regressions.nix.
#
# The gauges it writes (the `# TYPE` lines the worker's GrafanaMetricCoverageSpec reads for fleet families):
#   # TYPE kinowo_log_warn_lines gauge
#   # TYPE kinowo_log_caddy_502_lines gauge
#   # TYPE kinowo_log_rates_last_success_timestamp_seconds gauge
#
# ON FAILURE THE FILE IS LEFT AS IT WAS and its timestamp ages: LogRatesWatchStale fires at 30 minutes.
#
# ⚠️ THE FIRST SWITCH IS BY HAND: both units are new, and auto-apply refuses a switch that starts a unit the RUNNING closure has
# not listed in `restartableUnits` (see roles/synthetic-probes.nix).
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.logRates;
  textfileDir = config.fleet.observability.textfileDirectory;

  script = pkgs.writers.writePython3Bin "log-rates" {
    # The file follows the repository's line length, not flake8's default; and it keeps its own
    # `#!/usr/bin/env python3` (it runs standalone), which lands on line 2 here.
    flakeIgnore = [ "E501" "E265" ];
  } (builtins.readFile ../../files/log-rates.py);
in
{
  options.fleet.logRates = {
    enable = lib.mkEnableOption "the log-rate gauges (VictoriaLogs -> textfile gauges)";
    victoriaLogsUrl = lib.mkOption {
      type = lib.types.str;
      default = "http://${config.fleet.victoriaLogs.listenAddress}:${toString config.fleet.victoriaLogs.port}";
      defaultText = "http://<fleet.victoriaLogs.listenAddress>:<port>";
      description = "Where the logs are read from.";
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ script ];

    # ROOT, SO IT CAN PUBLISH INTO node_exporter's root-owned textfile directory; otherwise locked
    # down -- all it does is two HTTP queries and one file rename.
    systemd.services.log-rates = {
      description = "Publish log-rate gauges (WARN lines per app, Caddy 502s per host) from VictoriaLogs";
      after = [ "victoria-logs.service" "network-online.target" ];
      wants = [ "network-online.target" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = lib.escapeShellArgs [
          "${script}/bin/log-rates" "publish"
          "--url" cfg.victoriaLogsUrl
          "--out" "${textfileDir}/log-rates.prom"
        ];
        TimeoutStartSec = "4min";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ textfileDir ];
      };
    };

    systemd.timers.log-rates = {
      description = "Publish log-rate gauges from VictoriaLogs";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "2min";
        OnUnitActiveSec = "5min";
      };
    };

    fleet.autoApply.restartableUnits = [
      "log-rates.service"
      "log-rates.timer"
    ];
  };
}
