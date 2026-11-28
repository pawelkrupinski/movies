# Rotation of mongod.log, split out of mongodb.nix by concept.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.mongodb;
in
{
  config = lib.mkIf cfg.enable {
    # ROTATE mongod.log. `systemLog.logRotate = "reopen"` below is only half a rotation: it says
    # what mongod does when SIGNALLED, and until now nothing signalled it. The log had never
    # rotated since the host was built -- 1,046,210,345 bytes on 2026-09-05, four days, about
    # 260 MB/day on a 38 GB root.
    #
    # THE COST IS NOT DISK, IT IS THE FILE BEING UNREADABLE. `destination: file` means this is the
    # only place mongod explains itself, and its slow-query lines are what named the
    # `uptimeServiceTags` collection scan that turned out to be ~93% of the database's document
    # scanning. A gigabyte of it is a file nobody greps.
    #
    # `create` + SIGUSR1, NOT `copytruncate`, which races an appending writer and loses whatever
    # falls between the copy and the truncate. `reopen` exists precisely so the file can be moved
    # out from under mongod and reopened at the new path. `su` because the file is 0600
    # mongodb:mongodb.
    services.logrotate.settings.mongod = {
      files = cfg.logPath;
      frequency = "daily";
      rotate = 14;                # two weeks, and far less than 14x on disk once compressed
      compress = true;
      delaycompress = true;       # yesterday's file stays greppable without zcat
      missingok = true;           # a host that has not started mongod yet is not an error
      notifempty = true;
      create = "0600 mongodb mongodb";
      su = "mongodb mongodb";
      # SIGNAL ONLY IF MONGOD IS RUNNING, AND FAIL LOUDLY IF THE SIGNAL DOES NOT LAND. This read
      # `pkill … || true` until 2026-09-06, which made the one failure that matters invisible: if
      # the process name ever stops matching `--exact mongod`, logrotate renames the file, mongod
      # keeps appending to the now-unlinked inode, and rotation is permanently broken while
      # `mongod.log` reads as ~0 bytes and the disk fills behind it. That is the exact shape this
      # whole stanza exists to prevent, and `|| true` was hiding it.
      #
      # SIGNAL FIRST, THEN ASK A DIFFERENT QUESTION ABOUT THE FAILURE. Two earlier attempts at this
      # guard both failed the same way, and the reason is worth stating: `pgrep --exact mongod`
      # guarding `pkill --exact mongod` asks the SAME question twice, so it cannot tell "mongod is
      # not running" from "mongod no longer answers to that name" -- and the second is precisely the
      # drift that breaks rotation forever. Guarding on `systemctl is-active` instead had the mirror
      # flaw: a mongod alive but outside its unit took the quiet branch.
      #
      # So the signal is attempted unconditionally, and only its FAILURE is interpreted -- by the
      # unit, which is a different oracle from the process name. Not signalled and the unit is up:
      # the name has drifted, rotation is silently broken, fail the unit and let `SystemdUnitFailed`
      # say so. Not signalled and the unit is down: mongod is genuinely stopped, there is nothing to
      # signal, and the next start appends to the fresh file (`logAppend`). `pkill` also returns
      # non-zero when it matched but could not signal, which lands in the loud branch, correctly.
      #
      # `config.systemd.package` rather than `pkgs.systemd`: it is the systemd this host actually
      # runs, and the only spelling anything else in this tree uses.
      postrotate = ''
        ${pkgs.procps}/bin/pkill -SIGUSR1 --exact mongod && exit 0
        ${config.systemd.package}/bin/systemctl is-active --quiet mongodb && exit 1
        exit 0
      '';
    };

    # WITHOUT THIS THE ROTATION ABOVE CANNOT BE DEPLOYED, and the first attempt at it was backed
    # out for exactly that reason. `services.logrotate.settings` renders its config to a STORE PATH
    # that `logrotate.service` and `logrotate-checkconf.service` both name in their `ExecStart`
    # (verified with `systemctl cat` on the box, where checkconf is active(exited)) -- so changing
    # a setting changes both units. `fleet.autoApply` is default-deny on unit disturbance and
    # refuses the WHOLE switch when any one unit would move, which would hold back every later
    # merge staged onto this host until a person applied it.
    #
    # BOUNCING A LOG ROTATOR IS AS CHEAP AS A DISTURBANCE GETS: `logrotate.service` is a oneshot
    # the timer runs hourly, and restarting it at an arbitrary moment either rotates a log slightly
    # early or does nothing at all. Nothing outside this fleet can see it, and the
    # neverDisturbUnits floor (sshd, mongodb, k3s) is checked first and still protects mongod
    # itself.
    #
    # IT DOES NOT COVER ITS OWN INTRODUCTION. `nixos-auto-apply` reads this list from the closure
    # it is RUNNING, not the one it is judging, so the switch that first adds these names is
    # weighed without them -- the caveat container-image-gc.nix documents. This one wants a hand
    # apply; every edit after it is covered, and `AutoApplyBlocked` says so within a day if it is
    # forgotten.
    fleet.autoApply.restartableUnits = [ "logrotate.service" "logrotate-checkconf.service" ];

    # BOUNDED, BECAUSE THEY ARE FORGIVEN. systemd gives a oneshot no start timeout unless it declares
    # one, and a switch that restarts a running oneshot waits on its whole run -- fleet/auto-apply.nix
    # refuses to forgive an unbounded one (2026-11-16). Both take seconds; a rotation still running
    # after 15 minutes is hung (a postrotate signal that never returns), and failing it is what makes
    # `SystemdUnitFailed` say so.
    systemd.services.logrotate.serviceConfig.TimeoutStartSec = "15min";
    systemd.services.logrotate-checkconf.serviceConfig.TimeoutStartSec = "5min";
  };
}
