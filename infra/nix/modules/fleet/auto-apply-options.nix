# fleet.autoApply.* option declarations, split out of auto-apply.nix by concept (the unit and timer stay there).
{ lib, ... }:
{
  options.fleet.autoApply = {
    enable = lib.mkEnableOption ''
      activating the closure CI staged here, on a timer, when doing so would disturb nothing.

      ON BY DEFAULT: ./default.nix sets it with `mkDefault`, so every host that imports the fleet
      module is covered without being named in a list. This option's own default of `false` is what
      a host overrides to OPT OUT, which is the direction that needs a written reason.

      That reversal is safe because of what the gate PERMITS, not because the risk went away: with
      `reloadableUnits` and `restartableUnits` both empty -- their defaults, and this fleet's
      setting -- a switch that would stop, start, restart or reload a single unit is refused and
      left for a person. What is left is changing files, and the residual risk in that is
      activation scripts, the one part of a switch no pre-check can predict. `dryRun = true` is how
      to watch a host classify real merges without ever switching
    '';

    excludedBecause = lib.mkOption {
      type = lib.types.str;
      default = "";
      example = "mongo-1 must not activate anything unattended during the Fly cutover";
      description = ''
        Why this host is DELIBERATELY not auto-applied. Set it, with a reason, on a host that is
        meant to be left out.

        IT EXISTS BECAUSE `enable = false` AND "NOBODY HAS WIRED THIS UP YET" ARE THE SAME THING TO
        A MONITORING SYSTEM, and they need opposite responses. An alert on "a NixOS host publishing
        no auto-apply metric" is right to fire: every other alert in that group is then silent
        about the host, which is the absence of evidence rather than evidence it is fine. But a
        host excluded ON PURPOSE is not an oversight, and leaving it firing for ever teaches people
        to ignore the alert that catches the real ones.

        A non-empty reason publishes `nixos_auto_apply_excluded`, which such an alert accepts in
        place of a timestamp. An EMPTY reason publishes nothing, so a host nobody has configured
        still alerts -- silence has to stay the default, or this option becomes a way to turn the
        alert off by accident.

        The reason is carried as a LABEL because it is read by whoever is wondering why a host is
        not covered, and "somebody decided this" is only useful with the decision attached.
      '';
    };

    attribute = lib.mkOption {
      type = lib.types.str;
      default = "";
      example = "mongo-1";
      description = ''
        The host's attribute in `nixosConfigurations`, used as the `host` label on every metric so
        that a reading can be joined to the configuration it is about.

        STATED RATHER THAN DERIVED FROM `networking.hostName`, because the two are not reliably the
        same string -- a machine bootstrapped from a Hetzner image answers to whatever that image
        called it until the activation script in ./default.nix has run at least once, and a metric
        labelled with a hostname that changed under it is worse than no metric.

        EMPTY BY DEFAULT SO THE ASSERTION BELOW IS WHAT FAILS. A new host that forgets this would
        otherwise be refused by the module system with "The option `fleet.autoApply.attribute' was
        accessed but has no value defined", which names no host, no fix and no reason. With a
        default the build still fails -- it must -- but it fails saying what to write.
      '';
    };

    stagedSystem = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/nixdeploy/staged-system";
      description = ''
        The pin CI writes. Read from here rather than from `fleet.deployStaging` so that the two
        modules stay separable -- staging is useful without this one, and this one must be able to
        say "nothing has ever been staged here" rather than assume a path exists.

        ./observability.nix reads this same option for its own publisher, which is the reason it is
        an option at all rather than a literal in two files.
      '';
    };

    interval = lib.mkOption {
      type = lib.types.str;
      default = "30min";
      description = ''
        How often to look WHEN NOTHING HAS PUSHED, set to 30 minutes deliberately rather than to
        anything near the push latency. The primary trigger is a PATH UNIT on the pin directory, so
        a merge reaches a host in about a second and this timer is a BACKSTOP -- for an inotify
        event missed while the host was down, a pin written before the watcher started, or a pass
        that failed and wants retrying.

        IT IS DELIBERATELY NOT SHORTENED TOWARDS THE PUSH LATENCY, and the numbers are why. A pass
        is cheap but not free: measured on the fleet this was ported from, 6.9s wall and 1.17s CPU
        end to end, of which `switch-to-configuration dry-activate` is 0.35s -- and that dry run
        really does execute sops-install-secrets, so it touches the host's age key every time. At
        one minute that is an 11% duty cycle and ~1,440 sops runs per host per day, buying nothing
        the path unit has not already delivered. Latency is the push's job; this is only insurance
        against the push being missed.
      '';
    };

    reloadableUnits = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "prometheus-node-exporter.service" ];
      description = ''
        Units a reload may touch without the change counting as disruptive. DEFAULT DENY, and
        deliberately per unit rather than a blanket "reloads are fine": a reload leaves the process
        running, but `sshd` reloading a configuration that refuses every key is indistinguishable
        from a healthy reload until somebody tries to log in.

        EMPTY ON THIS FLEET -- see ./default.nix, which explains why the `[ "*" ]` bitcashier
        arrived at is not the starting position here and what evidence should move it.
      '';
    };

    restartableUnits = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "grafana.service" ];
      description = ''
        Units this host accepts being STOPPED, STARTED or RESTARTED by an unattended switch. Glob
        patterns, matched case-sensitively against the unit name (`fnmatch`), so a pattern covers a
        family whose membership changes without this list changing with it.

        DEFAULT DENY, and the default is this fleet's position: without an entry here a switch that
        would disturb ANY unit is refused and left for a person, which is what this module was
        built to do. An entry is a host saying "this particular service being bounced at an
        arbitrary moment is a cost I accept", and it is worth writing that sentence out for each
        one before adding it.

        THE COST IS NOT ONLY THE UNIT NAMED. A pattern forgives every FUTURE closure that touches a
        matching unit, not just the change in front of you -- so forgiving `grafana.service` also
        forgives a nixpkgs bump that restarts it in the middle of somebody reading a dashboard
        during an incident. That is a fine trade for Grafana and a terrible one for mongod, and the
        difference is not visible in the syntax.

        A path whose unit cannot be identified is never forgiven -- creating a `.wants` directory,
        say -- so this cannot be used to wave through structural changes nobody has read.
      '';
    };

    neverDisturbUnits = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "sshd.service" ];
      description = ''
        Units NO allow-list may forgive. Glob patterns, matched exactly as the two allow-lists are,
        and checked BEFORE either of them -- so a unit named here is refused however `*` the rest of
        the configuration is.

        WHY A THIRD LIST RATHER THAN A CAREFULLY WRITTEN ALLOW-LIST. Both allow-lists are globs, and
        the useful value for each turns out to be `*`, because anything narrower goes inert the
        moment a nixpkgs bump touches half the machine. `*` with nothing to carve out of it is an
        all-or-nothing switch, and it forgives every FUTURE closure as well as the one in front of
        you. This is what makes widening survivable later.

        This is the one list whose failure mode is REFUSING a switch somebody wanted, which is the
        direction this module errs in everywhere else. Add to it freely. ./default.nix sets the
        fleet floor as a plain list rather than an `mkDefault`, so a host's own entries MERGE with
        it and lowering the floor takes `lib.mkForce`.
      '';
    };

    startNewUnits = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Activate a closure whose only unit changes are units the RUNNING system does not have at
        all (and the links that enable them), even when no allow-list names them. A new unit has
        no process to disturb; starting it is its whole effect. Mounts, swaps, the applier's
        STATEFUL_UNITS floor and `neverDisturbUnits` are never covered. Added 2026-10-23: refusing
        new timers as `units_would_change` sent people to hand-run nix-env + switch.
      '';
    };

    routineUnits = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      # THE BUILT-IN FOUR ARE A DEFINITION BELOW (`config`), NOT THIS DEFAULT: an option's default is
      # DROPPED the moment any module defines the option, so a role adding its own units here
      # (roles/scheduled-dispatch.nix) would silently have taken `*.timer`, the exporters and the
      # applier's own unit off every host it is imported on. Definitions merge; a host that wants the
      # list replaced outright says so with `lib.mkForce`.
      default = [ ];
      description = ''
        Glob patterns naming units whose stop/start/restart -- or changed-but-skipped state, which
        is how this applier's own `restartIfChanged = false` unit arrives -- disturbs nothing
        anybody depends on. A routine timer also covers its same-named `.service` while that
        service is idle (dry-activate naming it as a restart is still refused).

        FENCED, unlike `restartableUnits`: `neverDisturbUnits` and the applier's built-in
        STATEFUL_UNITS floor (mongodb, k3s, sshd, prometheus, alertmanager, mounts, ...)
        outrank it, so `[ "*" ]` here still cannot restart a database. Naming
        `nixos-auto-apply.service` is what lets a change to `fleet.autoApply.*` roll itself out;
        drop it (`lib.mkForce` a list without it) to restore the old "the applier never applies
        itself" rule on a host. Built in, merged with every module's own entries: `*.timer`,
        `*-exporter.service`, `nixos-auto-apply.service`, `nixos-auto-apply.path`.
      '';
    };

    dryRun = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        Classify and publish, never switch. THIS IS HOW A HOST IS STAGED INTO AUTO-APPLY: turn it
        on, watch `nixos_auto_apply_info` across a week of real merges, and only then turn it off.

        On this fleet that week is worth taking on mongo-1 before anywhere else, because it is the
        one host where an unexpected activation costs data availability rather than a graph.
      '';
    };

    rollbackOnFailure = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Roll back when a unit that was healthy before the switch is failing after it. Cheap here in
        a way it is not in general, because the gate has already established that this switch
        restarts nothing, so the only things to undo are files.
      '';
    };
  };
}
