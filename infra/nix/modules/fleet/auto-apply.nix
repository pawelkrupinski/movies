# Activating what CI has already staged, when activating it would disturb nothing.
#
# PORTED FAITHFULLY from bitcashier's `nix/modules/fleet/auto-apply.nix`. Every number, every unit
# ordering and every option below is the one that fleet arrived at by measurement, and the
# temptation when porting a thing like this is to keep the mechanism and re-derive the parameters
# from first principles -- which loses exactly the knowledge that made it safe. Where a default has
# been changed for this fleet it says so and says why; where it has not, it has not.
#
# WHERE THIS SITS. fleetkit's deploy-staging.nix lets CI put a signed closure on this host and pin it at
# `/var/lib/nixdeploy/staged-system`, and deliberately lets it do nothing else -- the key is
# restricted to a forced command, `nixdeploy` has no sudo, and nothing activates. That stop is
# correct: activating is the step that can break a running machine, and a build server should not
# be the thing that decides to take it.
#
# This module takes that step for the changes where there is nothing to decide. If the staged
# closure would stop, start, restart or reload NOTHING, it is activated. Anything else -- including
# anything the classifier cannot categorise -- is left pinned and reported as owed.
# ../../files/nixos-auto-apply.py holds the argument in its header; the classification and the rest sit in the modules of ../../files/nixos_auto_apply/, split by concept.
#
# WHY A THREE-HOST FLEET WANTS THIS AT ALL, since the obvious objection is that three machines are
# few enough to deploy by hand. They are. The problem is not the deploy, it is the ACCUMULATION:
# the routine commits -- a package bump, an ssh key, a comment in a script -- are the ones nobody
# schedules a deploy for, and they pile up until a real deploy carries six months of unrelated
# change with it and nobody can say which part of it broke the host. Applying the inert ones
# continuously means the only pending change is ever the one somebody meant to make.
#
# IT PUBLISHES WHETHER OR NOT IT APPLIES. `dryRun = true` classifies and publishes without ever
# switching, which is how a host is staged into this. ./observability.nix additionally publishes
# `nixos_staged_pending` from OUTSIDE this module, which is the series that still says something on
# the day the applier itself is what has stopped.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.autoApply;

  # PYTHON RATHER THAN SHELL, and the only place in nix/files where that is true. The classifier
  # matches whole lines against a table, refuses the ones it does not know, and must still publish
  # a metric when it fails -- and a shell script that gets any of that subtly wrong fails in the
  # direction that ACTIVATES rather than the direction that refuses.
  #
  # writePython3Bin runs flake8 at build time, so a typo in a rarely-taken error path is a build
  # failure here rather than a surprise at 04:00 on a host. E501 is waived because this
  # repository's comment style is wider than 79 columns everywhere.
  applier = pkgs.writers.writePython3Bin "nixos-auto-apply"
    {
      libraries = [ ];
      flakeIgnore = [ "E501" "E722" "W503" "W504" ];
    }
    # THE SHEBANG IS DROPPED, and the reason only appears at BUILD time. writePython3Bin prepends
    # its own interpreter line, so the file's own `#!/usr/bin/env python3` lands on line 2 -- where
    # it is no longer a shebang but a block comment, and flake8 fails the build with `E265 block
    # comment should start with '# '`. Linting the source directly never sees it, because there the
    # shebang is line 1 and flake8 skips it.
    #
    # It cost bitcashier a fleet-wide staging run to find: `nix eval` of a drvPath does not run the
    # builder, so every configuration evaluating cleanly said nothing about whether one of them
    # would build. The shebang stays in the source file so it remains runnable and lintable on its
    # own.
    #
    # THE PIECES BESIDE IT ARE THE STORE COPY OF `nix/files/nixos_auto_apply/`. The script is split by
    # concept into modules that sit in that directory, and the built script lives in the store while
    # its siblings do not, so the one line of the source that puts its own directory on sys.path is
    # swapped for that copy's path. infra/test/test_nix_python_writers.py lints the modules with this
    # writer's ignores and fails when the line it swaps is no longer in the source.
    (builtins.replaceStrings
      [ ''sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "nixos_auto_apply"))'' ]
      [ ''sys.path.insert(0, "${../../files/nixos_auto_apply}")'' ]
      (lib.concatStringsSep "\n"
        (lib.drop 1 (lib.splitString "\n" (builtins.readFile ../../files/nixos-auto-apply.py)))));

  matchesUnit = import ../../lib/unit-glob.nix { inherit lib; };

  # A forgiven oneshot whose run may outlast this, restarted by a switch, holds the switch for its
  # whole run (the applier bounds a switch at 3600 s: nixos-auto-apply.py). Half of it, for headroom.
  maxRestartedOneshotSeconds = 30 * 60;

  oneshotStartBound = import ../../lib/oneshot-start-bound.nix;

  forgiven = unit:
    !(lib.any (matchesUnit unit) cfg.neverDisturbUnits)
    && lib.any (matchesUnit unit) (cfg.restartableUnits ++ cfg.routineUnits);

  longForgivenOneshots = lib.sort lib.lessThan (lib.attrNames (lib.filterAttrs
    (name: service:
      let
        serviceConfig = service.serviceConfig or { };
        timeout = oneshotStartBound serviceConfig;
      in
      (service.enable or true)
      && (service.restartIfChanged or true)
      && (serviceConfig.Type or "simple") == "oneshot"
      && (timeout == null || timeout > maxRestartedOneshotSeconds)
      && forgiven "${name}.service")
    config.systemd.services));
in
{
  imports = [ ./auto-apply-options.nix ];

  config = lib.mkMerge [

    # A DISABLED APPLIER MUST TAKE ITS METRIC WITH IT.
    #
    # Everything below is behind `mkIf cfg.enable`, so turning auto-apply off stops the timer and
    # leaves nixos-auto-apply.prom sitting in the textfile directory, FROZEN at the last pass. A
    # node_exporter textfile is not a heartbeat: it keeps being scraped and keeps being reported as
    # current, so a staleness alert on `nixos_auto_apply_last_attempt_timestamp_seconds` fires
    # forever -- and NOTHING can ever resolve it, because the only thing that would advance that
    # timestamp is the applier that was deliberately turned off.
    #
    # That is not hypothetical. bitcashier had a host alert continuously for two days on a metric
    # still labelled with the role it had been repurposed away from. An alert nobody can clear is
    # how a channel gets muted, which costs the alerts that mean something.
    #
    # THIS BRANCH IS REACHED BY NO HOST TODAY, and it stays regardless: it is what makes turning one
    # OFF later a clean operation rather than one that leaves a frozen metric alerting for ever. A
    # cleanup path that only runs on the day somebody needs it must already be there on that day.
    #
    # `r` rather than deleting it in an activation script: tmpfiles rules run on switch and on boot,
    # need no unit of their own, and are a no-op when the file is already gone.
    (lib.mkIf (!cfg.enable) {
      systemd.tmpfiles.rules = [
        "r ${config.fleet.observability.textfileDirectory}/nixos-auto-apply.prom"
      ];

      # ONLY WHEN A REASON WAS GIVEN. Publishing this unconditionally would silence the
      # not-covered alert on every host that has never heard of the module, which is precisely the
      # case it exists to catch.
      environment.etc."node-exporter/textfile.d/nixos-auto-apply-excluded.prom" =
        lib.mkIf (cfg.excludedBecause != "") {
          text = ''
            # HELP nixos_auto_apply_excluded This host is deliberately not auto-applied, and why.
            # TYPE nixos_auto_apply_excluded gauge
            nixos_auto_apply_excluded{reason="${cfg.excludedBecause}"} 1
          '';
        };
    })

    (lib.mkIf cfg.enable {
      fleet.autoApply.routineUnits = [
        "*.timer"
        "*-exporter.service"
        "nixos-auto-apply.service"
        "nixos-auto-apply.path"
      ];

      assertions = [
        {
          # A FORGIVEN ONESHOT THAT RUNS FOR HOURS MUST NOT BE RESTARTED BY A SWITCH. Forgiving a unit
          # (restartableUnits / routineUnits) lets the applier switch while it is running, and
          # switch-to-configuration stops a changed active unit and then WAITS on its start job --
          # for a oneshot, its whole run. roles/scheduled-dispatch.nix's guards run up to 14 h: any
          # closure touching them held the switch past the applier's 3600 s bound and ended
          # `switch_failed` (2026-11-15 review). `restartIfChanged = false` makes the switch leave
          # the running unit alone; its next start reads the new definition.
          #
          # Measured against the unit's DECLARED TimeoutStartSec (or TimeoutSec). A longer one, one
          # this cannot read, or NONE counts as long: systemd gives a oneshot no start timeout by
          # default, so an undeclared one is unbounded (../../lib/oneshot-start-bound.nix). Bound
          # it with a TimeoutStartSec of at most 30 min, or set restartIfChanged = false.
          assertion = longForgivenOneshots == [ ];
          message = ''
            ${config.networking.hostName}: these oneshot services are forgiven by
            fleet.autoApply.restartableUnits/routineUnits, may run longer than
            ${toString (maxRestartedOneshotSeconds / 60)} minutes (TimeoutStartSec), and keep the default
            restartIfChanged = true: ${lib.concatStringsSep ", " longForgivenOneshots}.
            A switch that changes one while it runs waits for the whole run, past the applier's
            one-hour switch bound. Set `restartIfChanged = false` on them (and forgive them as
            routineUnits), or declare a TimeoutStartSec of at most
            ${toString (maxRestartedOneshotSeconds / 60)} minutes. No TimeoutStartSec is unbounded.
          '';
        }
        {
          assertion = cfg.attribute != "";
          message = "fleet.autoApply.attribute must name this host's entry in nixosConfigurations.";
        }
        {
          # WITHOUT STAGING THERE IS NO PIN TO READ, and every pass would report "nothing has ever
          # been staged here" for ever. Better to refuse to build than to ship a timer that can
          # only ever publish an error.
          #
          # NOTE FOR THIS TREE: `fleet.deployStaging.authorizedKey` is UNSET until the CI keypair
          # exists, so this assertion is what currently stops a host evaluating. That is
          # deliberate and it is the honest state -- a fleet whose auto-apply is on but whose
          # staging channel is unconfigured is a fleet that silently never applies anything, which
          # is the exact failure this module exists to end. Mint the pair
          # (`ssh-keygen -t ed25519 -C ci-nix-stage` and
          # `nix key generate-secret --key-name kinowo-infra-1`), set both halves in the fleet
          # module, and the assertion goes quiet.
          assertion = config.fleet.deployStaging.authorizedKey != "";
          message = ''
            fleet.autoApply needs fleet.deployStaging enabled: it activates the closure CI stages,
            and stages nothing itself. Set fleet.deployStaging.authorizedKey (and
            trustedPublicKeys) fleet-wide, or set fleet.autoApply.enable = false on this host with
            fleet.autoApply.excludedBecause saying why.
          '';
        }
      ];

      systemd.services.nixos-auto-apply = {
        description = "Activate the staged closure if doing so would disturb nothing";

        # NOT restartIfChanged. A switch that changed this unit would restart the very process
        # running it, killing the pass mid-flight and leaving the lock file's mtime lying about how
        # long a holder has held it. The gate makes that nearly unreachable -- a changed unit blocks
        # the switch -- but "nearly" is the wrong standard for the thing that performs switches, and
        # nixpkgs' own `system.autoUpgrade` sets the same flag for the same reason.
        restartIfChanged = false;

        path = with pkgs; [
          nix # nix-env, to set the system profile before activating -- see the script
          systemd
          coreutils
        ];

        serviceConfig = {
          Type = "oneshot";
          User = "root";
          # BOUNDED, and no longer generous: nothing here builds. What must not happen is an
          # unbounded hang holding the lock, which would make every later pass report "already
          # running" for ever.
          TimeoutStartSec = "30min";
          ExecStart = lib.concatStringsSep " " ([
            (lib.getExe applier)
            "--host ${lib.escapeShellArg cfg.attribute}"
            "--staged-system ${lib.escapeShellArg cfg.stagedSystem}"
            "--metrics-file ${config.fleet.observability.textfileDirectory}/nixos-auto-apply.prom"
          ]
          ++ lib.optional (cfg.reloadableUnits != [ ])
            "--reloadable ${lib.escapeShellArg (lib.concatStringsSep "," cfg.reloadableUnits)}"
          ++ lib.optional (cfg.restartableUnits != [ ])
            "--restartable ${lib.escapeShellArg (lib.concatStringsSep "," cfg.restartableUnits)}"
          ++ lib.optional (cfg.neverDisturbUnits != [ ])
            "--never-disturb ${lib.escapeShellArg (lib.concatStringsSep "," cfg.neverDisturbUnits)}"
          ++ lib.optional cfg.startNewUnits "--start-new-units"
          ++ lib.optional (cfg.routineUnits != [ ])
            "--routine ${lib.escapeShellArg (lib.concatStringsSep "," cfg.routineUnits)}"
          ++ lib.optional cfg.dryRun "--dry-run"
          ++ lib.optional (!cfg.rollbackOnFailure) "--no-rollback-on-failure");

          # 1 IS "A CHANGE IS PENDING THAT A PERSON MUST DECIDE ON", which is an ordinary state for
          # a host to be in and must not paint the unit failed -- failed units are alarmed on
          # fleet-wide, and burying a real fault under a routine one is how an alarm stops being
          # read. 2 (nothing could be determined) IS a failure of this unit -- EXCEPT 3, which is
          # the one undetermined case that is not open-ended: this pass's own dry-activate lost the
          # Nix lock to the switch that is installing or updating it. EVERY HOST HITS THAT ON ITS
          # FIRST ADOPTION of this module, and it resolves itself by the next tick. See
          # LockContended in nixos-auto-apply.py.
          # 0 current, 1 pending, 3 lock-contended, 4 never-staged. Everything else -- i.e. a
          # genuine "I cannot tell what this host should be running" -- fails the unit loudly.
          #
          # 4 IS HERE BECAUSE OF THE FIRST DEPLOY TO EVERY NEW HOST. A machine that CI has not yet
          # staged to has no pin to read, which is a true and entirely expected state between
          # `convert-host` and the first run of the staging workflow. Left as a failure it made
          # `nixos-rebuild switch` return non-zero on a switch that had completely succeeded
          # (k3s-worker-1, 2026-08-29), which teaches an operator to disbelieve the exit code. The
          # verdict is still published to the textfile either way, so the alert rule remains the
          # thing that notices a host STUCK there.
          SuccessExitStatus = [ 0 1 3 4 ];
        };
      };

      # PUSH, NOT POLL. The pin is what changes, so the pin is what triggers -- this unit starts the
      # applier within about a second of CI writing `staged-system`, instead of up to `interval`
      # later.
      #
      # WHY A PATH UNIT IS THE RIGHT PUSH AND CI TRIGGERING IT IS NOT. The obvious alternative is to
      # let the staging job start the applier over the same ssh key, and that would spend the whole
      # security boundary this mechanism is built on: nix-stage-endpoint.sh is a forced command that
      # can ONLY receive and pin a signed closure, `nixdeploy` has no sudo, and nothing CI can say
      # activates anything. A path unit changes none of that. The trigger is a LOCAL consequence of
      # the pin already being written, so the trust boundary is exactly where it was and CI gains no
      # new verb.
      #
      # WATCHING THE DIRECTORY RATHER THAN THE SYMLINK, because the symlink is REPLACED rather than
      # written: `ln -sfn` in the endpoint unlinks and recreates it, which is a change to the
      # directory entry and not to the link. /var/lib/nixdeploy contains `staged-system` and nothing
      # else -- no temp files, no partial writes -- so this cannot self-trigger, and a copy that
      # never reaches the pin step produces no event at all.
      #
      # HARMLESS IF IT FIRES SPURIOUSLY. The applier holds /run/nixos-auto-apply.lock and reports
      # "already running" rather than overlapping, and a pass against an unchanged pin is
      # `up_to_date` -- one symlink read and a directory comparison.
      systemd.paths.nixos-auto-apply = {
        description = "Activate as soon as CI pins a closure, rather than at the next poll";
        wantedBy = [ "paths.target" ];
        pathConfig = {
          PathChanged = builtins.dirOf cfg.stagedSystem;
          Unit = "nixos-auto-apply.service";
        };
      };

      # THE BACKSTOP. Silence is not success: a push that is missed leaves a host silently behind,
      # so the timer stays even though it is no longer how a merge normally arrives.
      systemd.timers.nixos-auto-apply = {
        description = "Backstop poll, in case the pin change was never seen";
        wantedBy = [ "timers.target" ];
        timerConfig = {
          # NOT OnBootSec. That fires relative to actual boot time, and on a host that has already
          # been up for a while when this module is FIRST adopted, "boot + 5min" is already in the
          # past the instant the timer unit is created -- so systemd fires it essentially
          # immediately, which is exactly the pass that races the `nixos-rebuild switch` still
          # installing it and holding the Nix lock it needs. `OnActiveSec` instead counts from when
          # THIS unit was last activated, which is always in the future relative to itself: on first
          # install it is "5 minutes from now", and on a genuine reboot it is "5 minutes after
          # timers.target is reached", which is early in boot and close enough to the OnBootSec
          # behaviour it replaces. A later switch that leaves this unit's definition unchanged does
          # not restart it and so cannot re-arm this race either.
          OnActiveSec = "5min";
          OnUnitActiveSec = cfg.interval;
          # Hosts waking together would activate in lockstep. Nothing here is disruptive by
          # construction, but a fleet-wide simultaneous switch is still a fleet-wide simultaneous
          # change, and staggering costs nothing.
          RandomizedDelaySec = "5min";
          # Deliberately NOT Persistent: a host that was off does not need to catch up the instant
          # it boots -- the path unit fires on the next pin, and OnActiveSec covers the rest.
          Persistent = false;
          AccuracySec = "1min";
        };
      };
    })
  ];
}
