# fleet.prometheus.* option declarations, split out of prometheus.nix by concept.
{ config, lib, pkgs, ... }:

{
  options.fleet.prometheus = {
    enable = lib.mkEnableOption "Prometheus and Alertmanager";

    package = lib.mkOption { type = lib.types.package; default = pkgs.prometheus; defaultText = "pkgs.prometheus"; };
    alertmanagerPackage = lib.mkOption { type = lib.types.package; default = pkgs.prometheus-alertmanager; defaultText = "pkgs.prometheus-alertmanager"; };

    listenAddress = lib.mkOption {
      type = lib.types.str;
      default = config.fleet.privateAddress;
      defaultText = "config.fleet.privateAddress";
      description = ''
        THE PRIVATE ADDRESS, AND NEVER 0.0.0.0. Prometheus's own web UI has no authentication and
        its query API can read every metric this fleet has; Alertmanager's API can silence every
        alert. Both are reached over the private network or not at all.

        Substituted into the vendored config as well as passed on the command line, so the two
        cannot name different addresses -- the config scrapes Prometheus and Alertmanager by
        literal address, and a disagreement would leave the alarm not watching itself.
      '';
    };

    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/monitoring/prometheus";
      description = ''
        On the monitoring volume, which is mounted at the PARENT (/var/lib/monitoring).

        THE SAME HAZARD AS mongodb.nix's dbPath: with the volume absent this is an empty directory
        on the root disk and Prometheus starts a new, empty TSDB in it perfectly happily. The unit
        below carries `RequiresMountsFor` for that reason.
      '';
    };

    alertmanagerDataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/monitoring/alertmanager";
      description = ''
        Alertmanager's notification log and silences. On the volume as well -- losing it is not
        catastrophic, but it means every silence somebody set during an incident evaporates on a
        rebuild, which is exactly when they were relied on.
      '';
    };

    retention = lib.mkOption {
      type = lib.types.str;
      default = "90d";
      description = ''
        HOW MUCH HISTORY, AS AN INTENT. Ninety days covers "is this worse than the same week last
        quarter?", which is the question this fleet's seasonal traffic actually raises.

        IT IS NOT WHAT BOUNDS THE DISK. See `retentionSize`: time-based retention says how old data
        may be, not how large it may get, so a doubling of the target count or of series
        cardinality silently doubles the volume used with this value unchanged. Both are set here
        precisely because only one of them can be violated by adding a scrape target.
      '';
    };

    retentionSize = lib.mkOption {
      type = lib.types.str;
      default = "20GB";
      description = ''
        THE HARD BOUND ON DISK, and the one of the two retention settings that cannot be undone by
        somebody adding a job. When it bites, Prometheus drops the OLDEST blocks -- so the failure
        mode is a shorter history, which is recoverable, rather than a full volume, which takes the
        whole monitoring stack (and Grafana's sqlite beside it) down with it.

        20GB IS A GUESS SIZED AGAINST A VOLUME NOBODY HAS MEASURED HERE. It must stay comfortably
        under the monitoring volume's real size, with room for Grafana's database and the WAL --
        the correct way to revise it is to read `prometheus_tsdb_storage_blocks_bytes` after a
        month of real ingest, not to raise it because a graph looks short.
      '';
    };

    grafanaPort = lib.mkOption {
      type = lib.types.port;
      default = 3000;
      description = ''
        Where Grafana serves, so that Prometheus can scrape ITS metrics -- Grafana publishes alert
        rule evaluation and notification failures, which is the only way this stack notices that
        its own alerting has stopped. Kept in step with `fleet.grafana.port` by the assertion below
        rather than by two literals agreeing out of luck.
      '';
    };

    telegramBotTokenFile = lib.mkOption {
      type = lib.types.str;
      default = config.sops.secrets."alertmanager/telegram-bot-token".path;
      defaultText = ''config.sops.secrets."alertmanager/telegram-bot-token".path'';
      description = "Path to the @kinowobot bot token, from sops-nix. Alertmanager reads it at send time.";
    };

    # ── THE DEAD-MAN'S SWITCH ──────────────────────────────────────────────────────────────────
    deadMansSwitch = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
        Post the always-firing `MonitoringHeartbeat` every five minutes to an external check
        that alerts when the posts STOP -- the only alert on this fleet that still arrives when
        monitoring-1 itself is gone.

        ONE-TIME SETUP, before turning this on (nothing here can do it, and no credential is
        invented for it):
          1. Create a check at healthchecks.io (or any service taking a ping POST): period 5
             minutes, grace 10 minutes, notifying by email and Telegram -- NOT through this
             fleet's Alertmanager, which is what it watches.
          2. Put its ping URL in nix/secrets/monitoring-1.yaml as
             `alertmanager/dead-mans-switch-url` (`sops nix/secrets/monitoring-1.yaml`).
          3. Set `fleet.prometheus.deadMansSwitch.enable = true;` in hosts/monitoring-1.
        The check turns red about fifteen minutes after anything on the path stops.
      '';
      };
      pingUrlFile = lib.mkOption {
        type = lib.types.str;
        default = config.sops.secrets."alertmanager/dead-mans-switch-url".path;
        defaultText = ''config.sops.secrets."alertmanager/dead-mans-switch-url".path'';
        description = "The file holding the check's ping URL. Alertmanager reads it at send time.";
      };
    };

    # ── THE EMAIL PATH ─────────────────────────────────────────────────────────────────────────
    #
    # A SECOND DESTINATION IS A SECOND THING TO NOTICE HAS STOPPED WORKING, which is the reason
    # this file's header gives for everything going to one Telegram channel. The disk alerts get
    # email ANYWAY, and the trade is made honestly rather than talked out of: a filling disk is
    # the one class of alert here whose useful response is days away rather than minutes, so it
    # is the one worth having somewhere that survives a chat channel being muted or missed.
    #
    # THEY GO TO BOTH, NOT INSTEAD. An SMTP relay that starts rejecting is silent in exactly the
    # way an alerting path must not be, and email is the newer of the two paths here. Telegram
    # stays the one that is known to work; email is additional until it has earned otherwise.
    smtpSmarthost = lib.mkOption {
      type = lib.types.str;
      default = "smtp.resend.com:587";
      description = ''
        `host:port` of the SMTP submission endpoint. Resend by default: an API key is the
        password, so there is no mailbox password to rotate and no account whose 2FA settings
        can silently break sending -- which is what rules a personal Gmail out for this.
        587 (submission + STARTTLS), not 465: Alertmanager negotiates TLS on 587 and `require_tls`
        below refuses to send if the upgrade does not happen.
      '';
    };

    smtpUsername = lib.mkOption {
      type = lib.types.str;
      default = "resend";
      description = ''
        SMTP username. For Resend this is the literal string `resend` for every account -- the API
        key in `smtpPasswordFile` is what identifies you. Change both together if the relay moves.
      '';
    };

    smtpPasswordFile = lib.mkOption {
      type = lib.types.str;
      default = config.sops.secrets."alertmanager/smtp-password".path;
      defaultText = ''config.sops.secrets."alertmanager/smtp-password".path'';
      description = ''
        Path to the relay's API key, from sops-nix. Read at SEND time like the Telegram token, so
        it never reaches the world-readable Nix store.
      '';
    };

    alertEmailFrom = lib.mkOption {
      type = lib.types.str;
      default = "alerts@kinowo.net";
      description = ''
        Envelope sender. IT MUST BE AT A DOMAIN THE RELAY HAS VERIFIED, and kinowo.net now is
        (2026-09-05): DKIM at `resend._domainkey`, SPF and a bounce MX at `send`, all on
        SUBDOMAINS -- the apex MX still points at OVH and was never touched, which is the one
        thing a mail change here must not disturb.

        IT WAS `onboarding@resend.dev` FOR AN AFTERNOON, and the reason is worth keeping: Resend's
        shared sandbox sender delivers ONLY to the address that owns the account. That was fine
        with one recipient and would have failed silently on the second, which is the worst way for
        an alerting path to break. Measured both ways rather than assumed -- before verification
        `alerts@kinowo.net` returned `550 The kinowo.net domain is not verified`; after it, the
        same SMTP submission is accepted and Resend reports the message `delivered`.
      '';
    };

    alertEmailTo = lib.mkOption {
      type = lib.types.str;
      default = "pawel.krupinski@gmail.com";
      description = "Where the disk alerts land. One operator, one mailbox.";
    };

    externalUrl = lib.mkOption {
      type = lib.types.str;
      default = "http://localhost:9093";
      description = ''
        What the links inside an alert (Telegram, and the "Silence or inspect" line in the email
        body) point at.

        THIS FLEET HAS NO VPN. An earlier default here was `http://alertmanager.kinowo.internal:9093`
        -- a name chosen as if a private-network DNS existed that would resolve it for whoever
        clicked the link. It never did: there is no split-DNS, no `/etc/hosts` entry, and no
        WireGuard peer wiring that name up anywhere, on the laptop or on any host in the fleet (the
        "6PN peer" note in hosts/monitoring-1 is about a DIFFERENT `kinowo.internal` -- Fly's own
        app-internal DNS, torn down 2026-08-29 -- not this one). The link was dead from the day it
        was written, and stayed dead long enough to reach a real inbox before anyone clicked it.

        THE DEFAULT ABOVE ASSUMES NO PUBLIC PROXY IN FRONT OF ALERTMANAGER: reached with
        `ssh -N -L 9093:10.20.0.11:9093 root@<host>`, then a browser at `http://localhost:9093` --
        that tunnel is what `http://localhost:9093` names, so a link built from it matches the
        command a person would actually have to run. A HOST THAT PUBLISHES ALERTMANAGER BEHIND
        `fleet.publicProxy` (Google-gated, the way `hosts/monitoring-1` does since 2026-09-19 --
        see the header of roles/public-proxy.nix) MUST OVERRIDE THIS to that public name instead,
        the same way roles/grafana.nix's `rootUrl` default is a placeholder every host overrides to
        its real one. Leaving the tunnel default in place under a public vhost reproduces the exact
        bug this option's history warns about: a link that looks configured and resolves nowhere
        the recipient can reach.
      '';
    };

    nodeTargets = lib.mkOption {
      type = lib.types.listOf (lib.types.submodule {
        options = {
          address = lib.mkOption { type = lib.types.str; description = "Private address to scrape."; };
          host = lib.mkOption { type = lib.types.str; description = "The `host` label -- the machine's own hostname."; };
          role = lib.mkOption { type = lib.types.str; description = "The `role` label: mongodb, monitoring, k3s-worker."; };
          port = lib.mkOption {
            type = lib.types.port;
            default = 9100;
            description = ''
              node_exporter's port ON THE TARGET HOST -- which is `fleet.nodeExporterPort` over
              there, not here, so it is a plain default rather than a reference. 9100 is what
              modules/fleet/default.nix defaults that option to; if a host ever overrides it, this
              entry has to say so, and the symptom of forgetting is one machine sitting down while
              the other two are green.
            '';
          };
        };
      });
      default = [ ];
      description = ''
        THE FLEET'S node_exporters.

        THE ADDRESSES ARE NOT WRITTEN HERE AND SHOULD NOT BE. Each entry is expected to be read in
        flake.nix off the target host's OWN `fleet.privateAddress`, so this list carries references
        rather than literals and the two cannot drift. That is the bitcashier rule about address
        literals, and it earns its keep on a cloud fleet for a specific reason: a provider will
        eventually hand a decommissioned machine's address to the next one built, and a literal in
        a manifest keeps pointing at it.

        A MACHINE MISSING FROM THIS LIST IS SIMPLY NOT WATCHED, and nothing says so -- there is no
        service discovery here to notice it (see `nodeTargetsYaml` for why not). The backstop is
        that the list is short and lives beside the host declarations that produce it.
      '';
      example = lib.literalExpression ''
        [{
          address = self.nixosConfigurations.mongo-1.config.fleet.privateAddress;
          host = "mongo-1";
          role = "mongodb";
        }]
      '';
    };

    # ---------------------------------------------------------------------------------------------
    # THE TWO DEFAULTS BELOW ARE ADDRESS LITERALS, WHICH THIS FLEET OTHERWISE REFUSES TO WRITE.
    # ---------------------------------------------------------------------------------------------
    #
    # `nodeTargets` above spends a paragraph on why an address belongs to the host that owns it and
    # should be read off `fleet.privateAddress` in flake.nix rather than typed twice -- a cloud
    # provider eventually hands a decommissioned machine's address to the next one built, and a
    # literal keeps pointing at it.
    #
    # THESE TWO CARRY LITERALS ANYWAY, and it is the same compromise `fleet.logs.serverAddress`
    # makes in hosts/mongo-1: the reference form needs an edit to flake.nix (or to
    # hosts/monitoring-1), which the change that added these could not make. The defaults are
    # therefore a WORKING configuration rather than a correct one, and the fix is one override:
    #
    #     fleet.prometheus.mongodbExporterTargets = [{
    #       address = self.nixosConfigurations.mongo-1.config.fleet.privateAddress;
    #       host = "mongo-1";
    #       role = "mongodb";
    #     }];
    #     fleet.prometheus.kubeStateMetricsTargets = [
    #       "${self.nixosConfigurations.k3s-worker-1.config.fleet.privateAddress}:30080"
    #     ];
    #
    # Until then, a machine that moves has to be found in two files, and the symptom of missing one
    # is a target that sits down and reads as a dead exporter.

    mongodbExporterTargets = lib.mkOption {
      type = lib.types.listOf (lib.types.submodule {
        options = {
          address = lib.mkOption { type = lib.types.str; description = "Private address of the host running mongodb_exporter."; };
          host = lib.mkOption { type = lib.types.str; description = "The `host` label -- the machine's own hostname."; };
          role = lib.mkOption { type = lib.types.str; description = "The `role` label, matching the same machine's entry in `nodeTargets`."; };
          port = lib.mkOption {
            type = lib.types.port;
            default = 9216;
            description = ''
              mongodb_exporter's port ON THE TARGET HOST, which is `fleet.mongodbExporter.port`
              over there and not here -- so this is a plain default rather than a reference, the
              same shape as `nodeTargets`'s 9100.
            '';
          };
        };
      });
      default = [{ address = "10.20.0.13"; host = "mongo-1"; role = "mongodb"; }];
      description = ''
        Where mongodb_exporter runs. See roles/mongodb-exporter.nix for why it exists at all: it is
        the only thing on this fleet that can tell a mongod which is `active` and refusing writes
        from one which is `active` and healthy, and the application's change streams depend on the
        difference.

        EMPTY MEANS NO JOB, NOT A BROKEN ONE -- the scrape.d file is written with an empty
        `scrape_configs`, so turning the exporter off does not leave a target sitting red for ever.
        It does leave mongodb.rules' exporter-based alerts unable to fire, which is why each of
        them has an `absent()` companion.
      '';
    };

    kubeStateMetricsTargets = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ "10.20.0.12:30080" ];
      description = ''
        `address:port` of kube-state-metrics, reached through a NodePort on the private subnet.

        A BARE `address:port` RATHER THAN A SUBMODULE, because there are no useful target labels to
        attach: kube-state-metrics describes the whole cluster, so labelling the job with the host
        that happens to answer the scrape would produce series whose `host` label is true of the
        connection and false of the data. See `kubeStateMetricsYaml` above.

        WHY A NodePort AND NOT SERVICE DISCOVERY. Prometheus runs OUTSIDE the cluster on
        monitoring-1 and holds no kubeconfig, which is deliberate -- `kubernetes_sd_configs` would
        mean giving the monitoring stack a credential that can read every object in the cluster
        (Secrets included) in exchange for discovering one endpoint that never moves. The trade is
        in movies-gitops/kube-state-metrics/, in full, including what a NodePort costs.

        THE PORT IS FIXED AT 30080 AND MUST AGREE WITH THE Service MANIFEST. Nothing here can check
        that; a disagreement is a target that sits down.
      '';
    };

    corednsTargets = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ "10.43.0.10:9153" ];
      description = ''
        `address:port` of CoreDNS's metrics: the `kube-dns` Service's ClusterIP, port 9153.

        A CLUSTER IP, NOT A NodePort, AND IT WORKS ONLY BECAUSE PROMETHEUS SHARES A HOST WITH A k3s
        NODE. monitoring-1 is the k3s server, so its kube-proxy rules route 10.43.0.10 to the CoreDNS
        pod on whichever node it runs (k3s-worker-1 today) -- checked 2026-11-12 with a curl from the
        host. k3s fixes that address (`--cluster-dns`, 10.43.0.10 by default) and ships the Service
        with the metrics port, so nothing in movies-gitops has to change. Prometheus on a host that
        is not a k3s node would need a NodePort instead.

        ONE REPLICA, which k3s's bundled CoreDNS is. A second behind the Service would have
        kube-proxy alternate between two sets of counters -- phantom resets in every rate below
        (the web tier's replica note in scrape-kinowo-apps.yaml).

        k3s down on monitoring-1 takes the route with it: the target goes down and `TargetDown`
        names it, which is the truth from here.
      '';
    };

    fluxTargets = lib.mkOption {
      type = lib.types.listOf (lib.types.submodule {
        options = {
          address = lib.mkOption { type = lib.types.str; description = "`address:port` of one Flux controller's metrics NodePort."; };
          controller = lib.mkOption { type = lib.types.str; description = "The `controller` label -- which of the four this is."; };
        };
      });
      default = [
        { address = "10.20.0.12:30081"; controller = "source-controller"; }
        { address = "10.20.0.12:30082"; controller = "kustomize-controller"; }
        { address = "10.20.0.12:30083"; controller = "image-reflector-controller"; }
        { address = "10.20.0.12:30084"; controller = "image-automation-controller"; }
      ];
      description = ''
        The Flux controllers' metrics endpoints, reached through NodePorts on the private subnet.

        WHY ALL FOUR AND NOT JUST THE IMAGE ONES. A deploy needs every one of them:
        source-controller fetches the commit, image-reflector-controller scans the registry,
        image-automation-controller commits the winning tag, kustomize-controller applies it.
        Watching only the two with "image" in the name would leave the halves that fetch and apply
        unwatched, which is the "rule that looks like coverage" failure k3s.rules warns about.

        THE PORTS ARE FIXED AND MUST AGREE WITH movies-gitops/flux-metrics/services.yaml, for
        the same reason kube-state-metrics' 30080 is fixed. A disagreement is a target that sits
        down and reads as Flux being broken.
      '';
    };
  };
}
