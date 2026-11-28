# Where this host's logs go -- the shipper half of roles/victoria-logs.nix.
#
# THIS IS THE FILE THAT DECIDES WHETHER ANYBODY CAN INVESTIGATE A MACHINE THEY CANNOT SSH TO.
# modules/fleet/default.nix's header names the gap this fills: "VICTORIALOGS / promtail -- nothing
# ships logs off these boxes yet. `services.journald.storage = "persistent"` is the whole of the
# log retention story, and it is deliberately the first thing to revisit when an incident here
# needs evidence from a host that has rebooted." A persistent journal answers "what did this box
# do" only while the box is reachable, and it cannot answer "what did all three do in the same
# minute" at all.
#
# ==================================================================================================
# VECTOR, NOT PROMTAIL -- THE ONE REAL DIVERGENCE FROM bitcashier, AND WHY
# ==================================================================================================
#
# bitcashier ships with TWO promtail processes per host plus rsyslog, and every part of that shape
# is load-bearing OVER THERE and buys nothing HERE:
#
#   * TWO PROCESSES exist because promtail fans out to its clients from one goroutine over
#     UNBUFFERED channels, so a slow VictoriaLogs would stall shipping to Loki. There is no Loki
#     here and never was -- one destination, so nothing to fan out to and nothing to stall.
#   * rsyslog exists because that fleet's label set is a WIRE CONTRACT with dashboards that select
#     `{job="syslog", filename="/var/log/syslog"}`, and its pinned promtail 3.3.2 is built without
#     libsystemd and physically cannot read a journal. This fleet has no existing log dashboards to
#     be compatible with, so paying for a syslog daemon, a second copy of every line on disk, and a
#     logrotate rule to buy a label nobody queries yet would be porting the workaround without the
#     problem.
#   * THE PINNED PACKAGE (nix/packages/promtail-pinned.nix) exists to match a Puppet-managed half of
#     the same estate version for version. There is no second half here.
#
# So the shape is one agent reading the journal directly. Vector is chosen over VictoriaLogs' own
# `-journald.*` collector for one reason that decides it: THAT COLLECTOR ONLY READS THE LOCAL
# JOURNAL. It would cover monitoring-1 and leave mongo-1 and k3s-worker-1 -- the two machines you
# actually cannot ssh to when they are the problem -- shipping nothing. It also cannot read
# /var/log/pods at all, and see the Kubernetes section below for why that matters.
#
# WHAT IS KEPT IDENTICAL, so the two fleets stay comparable: the same store, on the same port, with
# the same `_stream_fields` discipline and the same "drop rather than retry forever" answer to the
# store being down. A query written against one fleet's VictoriaLogs means the same thing against
# the other's.
#
# ==================================================================================================
# HOW THIS SURVIVES VictoriaLogs BEING DOWN, WHICH IS A REQUIREMENT AND NOT A NICE-TO-HAVE
# ==================================================================================================
#
# The rule this whole file is written against: LOG SHIPPING MUST NEVER BE ABLE TO WEDGE A HOST.
# A monitoring component that can take down the thing it monitors is worse than no monitoring, and
# a log shipper is the component most likely to try -- its input is unbounded, its output is a
# machine that might be down, and the naive arrangement (block until the store accepts) turns an
# outage of one host into an outage of three. Four mechanisms, each covering a different half of it:
#
#   1. A DISK BUFFER on the sink, sized `bufferMaxSizeBytes`, under /var/lib/vector. While
#      VictoriaLogs is unreachable, events accumulate on local disk and are replayed when it comes
#      back -- so a monitoring-1 reboot costs nothing but a delay. It is a BOUNDED file, so the
#      worst case is a known number of megabytes on the root disk, not a full one.
#   2. `when_full: drop_newest` ON THAT BUFFER. This is the load-bearing line. Vector's default is
#      `block`, which applies backpressure all the way to the source -- and a blocked source is a
#      stopped source, which stops advancing its journal checkpoint, and the journal then rotates
#      underneath it and the logs are lost ANYWAY, silently, with a hung process to explain. Once
#      the buffer is full, dropping the newest events keeps the agent reading and keeps it current.
#      This is the same decision bitcashier makes with its VictoriaLogs client's five-retry backoff
#      and states in the same terms: for THIS store, dropping is the right answer.
#   3. `healthcheck.enabled: false`. Vector checks a sink's health at STARTUP; with it on, a host
#      that reboots while VictoriaLogs is down comes up with a shipper that refused to start, which
#      is precisely the moment its logs matter most. VictoriaLogs' own Vector documentation turns
#      this off for its own reason (its endpoint does not answer Elasticsearch's health probe), and
#      the availability argument is the better one.
#   4. THE JOURNAL IS THE SOURCE OF TRUTH, NOT THIS AGENT. Nothing here writes, rotates or consumes
#      the journal; journald keeps its own bounded ring on disk regardless. If vector dies, is
#      OOM-killed, or is stopped for an hour, the journal is untouched and the checkpoint means the
#      agent resumes where it left off rather than skipping to now. The unit below is deliberately
#      unable to hurt the host: bounded memory, the lowest I/O priority, a CPU weight below
#      everything else on the box, and a short stop timeout so a flush that cannot complete never
#      delays a reboot.
#
# WHAT IS STILL LOST, stated because a buffer sold as "no loss" is a lie: if VictoriaLogs is down
# for longer than the buffer holds, the newest events are dropped and nothing records which. The
# journal on the host still has them for as long as journald keeps them, so the recovery is manual
# and possible rather than automatic and invisible. Nothing alerts on this yet -- an alert on
# `vector_buffer_events_dropped_total` would be the right follow-up, and it needs a scrape target
# this module does not expose (see `api.enabled` below).
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.logs;

  yaml = pkgs.formats.yaml { };

  inherit (import ./logs-vector.nix { inherit config cfg lib yaml; }) configFile vectorConfig;
in
{
  imports = [ ./logs-options.nix ];

  config = lib.mkIf cfg.enable {
    fleet.logs.settings = vectorConfig;

    # THIS UNIT IS CHEAP TO BOUNCE, AND IT SAYS SO ITSELF RATHER THAN IN THREE HOST FILES.
    #
    # `restartableUnits` is default-deny and its description asks each entry to be a HOST saying
    # which bounce it accepts. This one is the same sentence on all three, because all three run
    # this shipper and the cost is a property of the shipper rather than of the machine -- so it is
    # written once, here, where the reasoning can sit next to the mechanism it depends on.
    #
    # THE SENTENCE: a vector restart at an arbitrary moment loses nothing. The journal CHECKPOINT
    # and the disk buffer both live under `stateDir`, so a restart resumes where it stopped instead
    # of skipping, and pod log files are fingerprinted by CONTENT rather than by offset, so a
    # re-read does not re-ship. What it costs is a few seconds during which lines are not shipped,
    # and the journal is still holding them -- the same trade this module already makes, in the
    # header, for the store being unreachable.
    #
    # WITHOUT IT EVERY CHANGE TO THIS FILE STRANDS EVERY OTHER. The rendered configuration is one
    # of vector.service's own `restartTriggers`, precisely so a changed pipeline is READ rather
    # than silently written -- which means an edit here disturbs the unit, the applier refuses the
    # whole closure, and every unrelated change staged for that host waits behind it, SILENTLY.
    #
    # ⚠️ IT DOES NOT COVER ITS OWN INTRODUCTION. `nixos-auto-apply` reads this list out of the
    # closure it is RUNNING, not the one it is judging, so the very switch that adds this name is
    # weighed without it and needs a hand apply. `AutoApplyBlocked` in nixos-deploy.rules says so
    # within a day if it is forgotten.
    fleet.autoApply.restartableUnits = [ "vector.service" ];

    assertions = [
      {
        assertion = cfg.serverAddress != "";
        message = ''
          fleet.logs.serverAddress is required: with nowhere to ship to, vector starts, reads the
          journal, and discards it -- which looks exactly like a working shipper from the host's
          side. Set it to monitoring-1's private address.
        '';
      }
    ];

    # THE CONFIG LIVES AT /etc/vector/vector.yaml, NOT AT A STORE PATH, and that is a choice about
    # the person reading it rather than about Nix -- the same one roles/prometheus.nix makes and
    # for the same reason: a runbook that says "check /etc/vector/vector.yaml" is read at an
    # unsociable hour while the thing it describes is misbehaving, and a store hash in that
    # sentence would be correct and useless.
    environment.etc."vector/vector.yaml".source = configFile;

    systemd.services.vector = {
      description = "Vector -- ships this host's logs to VictoriaLogs";
      documentation = [ "https://vector.dev/docs/" ];
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];

      # WITHOUT THIS, A CONFIG CHANGE IS WRITTEN AND NEVER READ. The file is in `environment.etc`,
      # so activation replaces it -- but the UNIT is unchanged, systemd restarts nothing, and
      # vector goes on running the topology it parsed at its last start while the closure hash
      # advances and the host reports itself current. roles/prometheus.nix carries the same trigger
      # against the same trap, which bitcashier measured on its own fleet.
      restartTriggers = [ configFile ];

      # VECTOR'S journald SOURCE SHELLS OUT TO `journalctl`. Left to the ambient PATH this works by
      # accident on NixOS (systemd is in systemPackages) and fails on any host where it is not --
      # as a source that produces no events, not as an error. Naming the closure's own systemd is
      # one line and removes the accident.
      path = [ pkgs.systemd ];

      serviceConfig = {
        ExecStart = "${cfg.package}/bin/vector --config /etc/vector/vector.yaml";

        # `always`, NOT `on-failure`. A shipper that exits cleanly for any reason must come back;
        # the state that must never persist is "this host stopped logging and nothing said so".
        # RestartSec is long enough that a genuinely broken config presents as a slow restart loop
        # in `systemctl status` rather than as a hot one that hides the error message.
        Restart = "always";
        RestartSec = "10s";

        # ROOT, AND NOT BY OVERSIGHT -- the same conclusion bitcashier's promtail unit reaches and
        # writes down. Two things need it and neither can be had another way: the journal
        # (`SupplementaryGroups=systemd-journal` would cover this half) and /var/log/pods, whose
        # directories are root-owned 0755 with no group anything else can join. `DynamicUser` would
        # additionally change the ownership of the checkpoint directory on every rebuild.
        #
        # What narrows it is the sandbox below: the process may write exactly one directory, has no
        # device access, and cannot gain privileges.
        User = "root";
        Group = "root";

        StateDirectory = builtins.baseNameOf cfg.stateDir;
        StateDirectoryMode = "0700";

        # ------------------------------------------------------------------------------------
        # THE HOST MUST ALWAYS WIN. See mechanism 4 in the header.
        # ------------------------------------------------------------------------------------
        #
        # A HARD MEMORY CEILING, so that if this process ever misbehaves the kernel kills THIS and
        # not mongod, Prometheus or the k3s control plane -- on a 4GB box the OOM killer takes the
        # largest process, and left unbounded a shipper replaying a large buffer could become it.
        # Losing the shipper costs log lines that are still in the journal; losing the database
        # costs the service. 512M is a ceiling, not a budget: normal use is a small fraction of it.
        MemoryMax = "512M";

        # BELOW EVERYTHING. systemd's default is 100; Prometheus runs at 400 and Alertmanager at
        # 300 on monitoring-1, and k3s and mongod sit at the default. Shipping logs is the least
        # urgent thing any of these machines does, and unlike a Prometheus scrape gap a delay here
        # is recoverable -- the events wait in the buffer.
        CPUWeight = 50;
        IOSchedulingClass = "best-effort";
        # 7 is the LOWEST best-effort priority. Reading the journal and flushing a buffer must never
        # compete with mongod's writes or etcd's fsyncs for the disk.
        IOSchedulingPriority = 7;

        # A FLUSH THAT CANNOT COMPLETE MUST NOT DELAY A REBOOT. If VictoriaLogs is unreachable,
        # vector's graceful shutdown waits on in-flight requests; without a short bound, `reboot`
        # on a host during an incident hangs for systemd's 90s default on the log shipper, of all
        # things. The disk buffer is durable, so what a SIGKILL costs here is at most the batch in
        # flight -- which is the same thing the outage was already costing.
        KillSignal = "SIGTERM";
        TimeoutStopSec = "30s";

        NoNewPrivileges = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictSUIDSGID = true;
        # `strict`, with exactly one writable path. Note that read access is UNAFFECTED by this --
        # /var/log/journal and /var/log/pods stay readable, which is all this process wants from
        # them.
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.stateDir ];
        UMask = "0077";
      };
    };

    # NO FIREWALL PORTS. This agent listens on nothing (`api.enabled = false`) and only makes
    # OUTBOUND connections to monitoring-1:9428, which is an established flow that conntrack passes
    # without any rule naming it. Said out loud because bitcashier's promtail DOES bind ports and a
    # reader comparing the two files would otherwise read the absence as an omission.
  };
}
