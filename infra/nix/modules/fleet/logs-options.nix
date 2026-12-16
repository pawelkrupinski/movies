# fleet.logs.* option declarations, split out of logs.nix by concept.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.logs;
  yaml = pkgs.formats.yaml { };
  inherit (import ./logs-vector.nix { inherit config cfg lib yaml; }) podLogSources;
in
{
  options.fleet.logs = {
    enable = lib.mkEnableOption "shipping this host's journal to the fleet's VictoriaLogs";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.vector;
      defaultText = "pkgs.vector";
      description = "From the pinned nixpkgs, for the reason roles/victoria-logs.nix gives for its own package option.";
    };

    serverAddress = lib.mkOption {
      type = lib.types.str;
      default = "";
      description = ''
        The address of the host running `fleet.victoriaLogs` -- monitoring-1 -- as a bare IPv4.

        AN ADDRESS, NOT A NAME, for the same reason roles/k3s-agent.nix gives for `serverAddr`:
        this is read on a freshly built host before anything resolves reliably, and a shipper that
        failed for want of a resolver is diagnosed as a firewall or credential problem for far
        longer than it deserves. bitcashier uses a flat Consul name here and needs a whole
        systemd-resolved stanza to make it resolvable; there is no Consul on this fleet.

        NO DEFAULT, so that a host cannot half-enable this and ship nowhere. Like `k3sAgent.serverAddr`
        it is EXPECTED TO BE READ IN flake.nix off monitoring-1's own `fleet.privateAddress`, so
        that no literal address exists to outlive the machine it named. Until that wiring exists the
        host files carry the literal, exactly as hosts/k3s-worker-1 already does for its cluster
        join -- which is the precedent, and also the reason the wiring is worth doing once for both.
      '';
    };

    serverPort = lib.mkOption {
      type = lib.types.port;
      default = 9428;
      description = ''
        VictoriaLogs' port ON monitoring-1 -- which is `fleet.victoriaLogs.port` over there, not
        here, so it is a plain default rather than a reference. If that host ever moves off 9428,
        every shipper has to be told, and the symptom of forgetting is a fleet that quietly stops
        logging while every unit stays green.
      '';
    };

    stateDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/vector";
      description = ''
        Checkpoints and the sink's disk buffer. ON THE ROOT DISK, DELIBERATELY, on every host
        including monitoring-1: this must work on hosts that have no volume at all, and its size is
        bounded by `bufferMaxSizeBytes` rather than by whatever disk it lands on. Created and owned
        by `StateDirectory=` in the unit below -- unlike the monitoring volume's directories, this
        is a plain path under /var/lib and systemd can make it.
      '';
    };

    bufferMaxSizeBytes = lib.mkOption {
      type = lib.types.int;
      default = 268435488;
      description = ''
        THE CEILING ON WHAT AN OUTAGE COSTS THE HOST -- the size of the on-disk sink buffer, in
        bytes. ~256 MiB, which is Vector's documented MINIMUM for a disk buffer (268435488 exactly,
        not 268435456 -- it refuses to start on a smaller value, and the odd number is not a typo).

        THE MINIMUM IS ALSO THE RIGHT VALUE HERE, which is convenient rather than lucky: the point
        of the buffer is to ride out a monitoring-1 reboot or a VictoriaLogs restart -- minutes --
        not to be an offline log store. A bigger buffer does not buy a longer outage of any
        interesting length, and it does put more of the ROOT disk of a database host at the disposal
        of a log shipper. The journal is still on the host either way; see the header for what a
        longer outage actually loses.

        HOW LONG 256 MiB LASTS IS A GUESS AND NOT A MEASUREMENT. Three hosts' journals are a few
        hundred MB/day uncompressed between them, which puts a single host's share at hours -- but
        the app worker pod on k3s-worker-1 is application output and could be an order of magnitude
        either side of that. Revisit against `vector_buffer_byte_size` once there is one to read.
      '';
    };

    kubernetesPodLogs = {
      enable = lib.mkEnableOption ''
        reading container logs from /var/log/pods as well as the journal.

        ON FOR ANY HOST THAT RUNS PODS. containerd does NOT write container output to the journal,
        so without this a k3s node ships k3s's own units and nothing the cluster runs -- see the
        long note above podLogSources
      '';

      logRoot = lib.mkOption {
        type = lib.types.str;
        default = "/var/log/pods";
        description = ''
          Where the CRI runtime writes container logs; k3s uses the kubelet default. The layout is
          `<logRoot>/<namespace>_<pod>_<uid>/<container>/<restart-count>.log`, and BOTH regexes in
          the transform above depend on that shape -- a different root is fine, a different layout
          is not.
        '';
      };
    };

    settings = lib.mkOption {
      type = lib.types.attrs;
      internal = true;
      readOnly = true;
      description = ''
        The rendered vector configuration, as a VALUE, for tests to read.

        NOT SET BY ANYONE -- it is this module's own output, exposed for the same reason
        fleetkit's `nix/files/nixos-closure-metrics.sh` is a file rather than an inline activation fragment: so
        something other than the running host can ask it what it says. `test/test_log_fields.sh`
        takes the pod-log transform out of here and runs the REAL vector against it.

        THE YAML FILE CANNOT SERVE THAT PURPOSE, and the difference is not stylistic. It is
        produced by a derivation that builds on the target's platform, so `nix build` on it from a
        developer's aarch64-darwin machine fails `platform mismatch` -- the config would be
        testable only on Linux, which is how a test ends up running exclusively in CI. An attrset
        is evaluated, not built, so it reads the same everywhere.
      '';
    };
  };
}
