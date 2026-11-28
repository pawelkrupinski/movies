# What a host has to say about itself: the fleet.* option declarations, split out of default.nix by concept.
{ lib, ... }:
{
  # -----------------------------------------------------------------------------------------------
  # What a host has to say about itself
  # -----------------------------------------------------------------------------------------------

  options.fleet = {
    role = lib.mkOption {
      type = lib.types.str;
      example = "mongo";
      description = ''
        What this machine is for, in one word. It must AGREE WITH THE `role` LABEL
        infra/terraform/server.*.tf puts on the same server -- the label is what
        `hcloud_firewall_attachment`, the ansible inventory and any future service discovery select
        on, and this is what the host publishes about itself in the `machine` inventory gauge. Two
        answers to "what is this box" is how a machine ends up excluded from a sweep that was
        supposed to cover it and included in one that was not.
      '';
    };

    environment = lib.mkOption {
      type = lib.types.str;
      default = "prod";
      description = ''
        Matching the `env` label in terraform. Every host in this fleet is `prod` today, which is
        precisely why it is an option rather than a literal: the first non-prod machine must be
        able to say so without editing a module every other host also reads.
      '';
    };

    privateAddress = lib.mkOption {
      type = lib.types.str;
      example = "10.20.0.13";
      description = ''
        This host's address on the 10.20.0.0/24 private network, and the value colmena uses as
        `deployment.targetHost`.

        IT IS THE ADMINISTRATIVE PATH AND THE DATA PATH BOTH. Mongo listens here, Prometheus
        scrapes here, k3s joins here, and node_exporter binds here and nowhere else. Hetzner's edge
        firewall does not filter this interface at all (see infra/terraform/firewall.tf), so
        "unreachable from the internet" for those services is a property of the BIND ADDRESS, not
        of a rule -- which is why this option exists rather than each service naming an address of
        its own and one of them getting it wrong.

        NO DEFAULT, DELIBERATELY. A host that forgets it must fail to build, because the failure
        mode of a wrong or missing value here is a node_exporter that cannot bind (it exits, it
        does not retry) and a mongod listening somewhere nobody expects.
      '';
    };

    publicAddress = lib.mkOption {
      type = lib.types.str;
      default = "";
      example = "178.105.221.61";
      description = ''
        The host's public IPv4, as pinned in infra/terraform/primary_ips.tf.

        IT EXISTS BECAUSE THERE IS NO MACHINE INSIDE THE PRIVATE NETWORK THAT CAN DEPLOY. bitcashier
        stages closures from a self-hosted runner on 10.0.0.0/8 and therefore never needed a public
        address in the flake at all. Here CI is `ubuntu-latest` on GitHub's own infrastructure, so
        `bin/stage-nixos-closures` reaches every host over this address -- see that file, which
        reads exactly this attribute rather than carrying a roster of its own.

        Empty means "this host cannot be staged onto", and the staging tool reports that as a
        FAILURE rather than skipping it. That is the right direction: a host nobody can copy a
        closure to is a host that will silently stop tracking main.
      '';
    };

    privateInterface = lib.mkOption {
      type = lib.types.str;
      default = "enp7s0";
      description = ''
        The NIC carrying `privateAddress`. `enp7s0` is what these hosts actually present the second,
        network-attached card as -- read off k3s-worker-1 on 2026-08-29, running NixOS 26.05 with
        kernel 6.18.

        IT WAS `ens10` UNTIL THAT WAS CHECKED, AND THE COMMENT BELOW IS WHY THAT MATTERED. Every
        private rule on the first converted host was installed against an interface that does not
        exist: `iptables -S` listed `-A nixos-fw -i ens10 --dport 9100 -j nixos-fw-accept` and read
        perfectly, while the default policy quietly dropped every Prometheus scrape and every k3s
        join. Nothing failed; it simply did not work. Older Hetzner images do present ens3/ens10,
        which is where the wrong value came from -- so do not assume either name, CHECK
        (`ip -brief addr`), and note that ./firewall.nix now installs a unit that checks for you.

        NAMED HERE RATHER THAN IN EACH RULE, and the reason is a trap bitcashier paid for twice:
        iptables ACCEPTS a rule naming an interface that does not exist. It installs, it reads
        correctly in `iptables -S`, and it never matches -- so a firewall scoped to a misspelled or
        renamed interface opens nothing and reports nothing. One option, read by ./firewall.nix, is
        one place for that to be wrong.
      '';
    };

    publicInterface = lib.mkOption {
      type = lib.types.str;
      default = "enp1s0";
      description = ''
        The NIC carrying the public address. Recorded for completeness and for the same
        rename-safety reason as `privateInterface`; note that ./firewall.nix deliberately scopes
        nothing by this name -- see the note there about why the public rules are unqualified.
      '';
    };

    nodeExporterPort = lib.mkOption {
      type = lib.types.port;
      default = 9100;
      description = ''
        node_exporter's own upstream default, and this fleet keeps it.

        WORTH A SENTENCE ONLY BECAUSE THE PORT THIS WAS PORTED FROM IS NOT 9100. bitcashier runs it
        on 9101 and has an incident behind that number: Prometheus there discovers targets through
        the Hetzner API and relabels every server to `<private ipv4>:9101`, so a host on 9100 was
        not a missing target but a permanently-down one, and it scraped `up == 0` for weeks while
        looking configured. Here Prometheus is a static scrape config on monitoring-1 and the port
        is written in exactly two places -- this option and that config -- so 9100 is safe and is
        what infra/terraform/firewall.tf already documents as the private-network port.
      '';
    };

    reboot.waitFor = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "mongodump.service" ];
      description = ''
        Units a reboot must not cut off: while one of them runs, fleetkit's rolling-reboot
        (infra/bin/rolling-reboot, the /nixos page's "Reboot") WAITS for it -- bounded, saying so --
        and refuses the host if it is still running at the bound. It reads this list from the flake
        (fleetkit adapters.InFlightWork), so the role that owns the work names it here and no list
        in the tool has to know.

        WHY (2026-11-10). A rolling reboot kexec'd mongo-1 at 03:27:36, 7 s after the nightly
        mongodump (started 03:25:47) finished. Had it still been running, the dump would have been
        lost, and its timer's `Persistent = true` would not have run it again: the timer DID fire.

        A unit named here must be one this host defines (asserted below), and must not be
        `RemainAfterExit`: that stays `active` after its work is done, and every reboot would wait
        for it until the bound. Auto-apply needs no copy of this list: a switch that would restart
        a running oneshot is already refused (nix/files/nixos-auto-apply.py, ROUTINE UNITS: "a
        backup mid-flight"), and auto-apply never reboots.
      '';
    };
  };
}
