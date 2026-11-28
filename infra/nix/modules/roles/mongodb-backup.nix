# mongod's nightly dump and its off-box pull account, split out of mongodb.nix by concept. The options
# stay in ./mongodb.nix (fleet.mongodb.backup.*); this file is the behaviour they switch on.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.mongodb;
  pullEnabled = cfg.backup.enable && cfg.backup.offBoxPull.authorizedKey != "";

  # THE DUMP. A script rather than an ExecStart one-liner, because it does four things (dump,
  # rotate, publish a metric, fail loudly) and a one-liner would do the first and silently skip the
  # rest on any non-zero exit.
  mongodumpScript = pkgs.writeShellScript "kinowo-mongodump" ''
    set -euo pipefail

    stamp="$(${pkgs.coreutils}/bin/date -u +%Y%m%dT%H%M%SZ)"
    target="${cfg.backup.directory}/$stamp"

    # WRITTEN UNDER `.partial-`, RENAMED ONLY ONCE mongodump HAS EXITED 0. A stamp directory is then
    # a COMPLETED dump by construction, which is what the off-box puller (roles/mongodb-offbox-
    # backup.nix) relies on to take "the newest one" without asking whether it is finished -- and
    # what keeps a failed dump out of the rotation count and the size metric below. The glob
    # `*/` skips dot-directories, so a partial is invisible to both. A dump that died is cleared at
    # the start of the next one rather than left to accumulate.
    partial="${cfg.backup.directory}/.partial-$stamp"
    ${pkgs.coreutils}/bin/rm -rf ${cfg.backup.directory}/.partial-*

    # --config FOR THE PASSWORD, never --password. Everything on a command line is readable by
    # every local user through /proc, and `ps` on a database host is the first place a curious
    # process looks. The config file is rendered by sops-nix into /run (0400) and never enters the
    # store. The USERNAME is on the command line on purpose -- it is not a secret, and the mongo
    # tools' config file does not accept it anyway.
    ${cfg.toolsPackage}/bin/mongodump \
      --config=${cfg.backup.credentialsFile} \
      --username="${cfg.backup.username}" \
      --authenticationDatabase=admin \
      --host="${cfg.backup.host}" \
      --port=${toString cfg.port} \
      --gzip \
      --oplog \
      --out="$partial"
    ${pkgs.coreutils}/bin/mv "$partial" "$target"

    # ROTATION BY COUNT, NOT BY AGE. `find -mtime +N -delete` deletes the old dumps whether or not
    # any NEW ones succeeded -- so a fortnight of silently failing dumps ends with a backup
    # directory that is empty and a disk that looks healthy. Keeping the N most recent by name
    # (they sort chronologically because the stamp is ISO-8601 UTC) cannot delete the last copy,
    # whatever the timer has been doing.
    ${pkgs.coreutils}/bin/ls -1d ${cfg.backup.directory}/*/ 2>/dev/null \
      | ${pkgs.coreutils}/bin/sort \
      | ${pkgs.coreutils}/bin/head -n "-${toString cfg.backup.keep}" \
      | ${pkgs.findutils}/bin/xargs -r ${pkgs.coreutils}/bin/rm -rf --

  '';

  # PUBLISHING THE RESULT IS A SEPARATE SCRIPT BECAUSE IT RUNS AS A DIFFERENT USER. The dump runs as
  # `mongodb`; the textfile directory is created root-owned 0755 by
  # modules/fleet/observability.nix and shared by every publisher on the host, so `mongodb` cannot
  # create a file in it. The unit below runs this through `ExecStartPost=+`, systemd's prefix for
  # "with full privileges, ignoring User=", which is the narrow way across that boundary. BOTH
  # ALTERNATIVES ARE WORSE: opening the shared directory to a group opens it for every publisher,
  # and running the whole dump as root gives a backup job more than it needs for the sake of two
  # lines of metrics.
  #
  # ExecStartPost RUNS ONLY IF ExecStart SUCCEEDED, which is the point -- the timestamp means "a
  # dump completed", not "the unit ran". mongodb.rules alerts on the age of it AND on its absence,
  # because a stale-timestamp alert cannot fire if the timestamp stops being published at all.
  publishDumpMetrics = pkgs.writeShellScript "kinowo-mongodump-metrics" ''
    set -euo pipefail

    latest="$(${pkgs.coreutils}/bin/ls -1d ${cfg.backup.directory}/*/ | ${pkgs.coreutils}/bin/sort | ${pkgs.coreutils}/bin/tail -n1)"
    size_bytes="$(${pkgs.coreutils}/bin/du -sb "$latest" | ${pkgs.coreutils}/bin/cut -f1)"

    # Written to a temporary file and RENAMED, never written in place: node_exporter reads this
    # directory on every scrape, and a half-written .prom is a parse error that discards the WHOLE
    # file -- so an in-place write would occasionally blank every other publisher's metrics too.
    tmp="${cfg.backup.textfileDirectory}/mongodump.prom.$$"
    {
      echo "# HELP kinowo_mongodump_last_success_timestamp_seconds Unix time of the last mongodump that completed."
      echo "# TYPE kinowo_mongodump_last_success_timestamp_seconds gauge"
      echo "kinowo_mongodump_last_success_timestamp_seconds $(${pkgs.coreutils}/bin/date +%s)"
      echo "# HELP kinowo_mongodump_last_size_bytes Size on disk of the last completed mongodump."
      echo "# TYPE kinowo_mongodump_last_size_bytes gauge"
      echo "kinowo_mongodump_last_size_bytes $size_bytes"
    } > "$tmp"
    ${pkgs.coreutils}/bin/mv "$tmp" ${cfg.backup.textfileDirectory}/mongodump.prom
  '';
in
{
  config = lib.mkIf cfg.enable {
    # The dump's credentials, as a mongodump `--config` document. Rendered into /run by sops-nix at
    # start; never in the store, and never on a command line. See `backup.credentialsFile`.
    sops.templates."mongodump.conf" = {
      owner = "mongodb";
      mode = "0400";
      # ONLY THE PASSWORD. The mongo tools' `--config` file accepts a short, fixed set of keys
      # (`password`, `uri`, `sslPEMKeyPassword`) and NOT a username -- a `username:` key here is
      # silently not what you think it is. The username goes on the command line below, where it
      # belongs: it is not a secret, and putting it in the file would look like it was protected.
      content = ''
        password: ${config.sops.placeholder."mongodb/backup-password"}
      '';
    };
    sops.secrets."mongodb/backup-password" = { };

    # THE PULLER'S ACCOUNT. A system user with a real shell because sshd runs the forced command
    # THROUGH the user's shell, and a nologin shell refuses it before rrsync is ever reached. The
    # shell is never interactive: `command=` replaces whatever the client asked for.
    users.groups.${cfg.backup.offBoxPull.user} = lib.mkIf pullEnabled { };
    users.users.${cfg.backup.offBoxPull.user} = lib.mkIf pullEnabled {
      isSystemUser = true;
      group = cfg.backup.offBoxPull.user;
      shell = pkgs.bashInteractive;
      openssh.authorizedKeys.keys = [
        ''command="${pkgs.rrsync}/bin/rrsync -ro ${cfg.backup.directory}",restrict ${cfg.backup.offBoxPull.authorizedKey}''
      ];
    };

    # A REBOOT WAITS FOR A RUNNING DUMP (fleet.reboot.waitFor): cut off, last night's copy is lost,
    # and the timer's `Persistent` does not run it again, because the timer did fire (2026-11-10:
    # a rolling reboot kexec'd this host 7 s after the dump ended).
    fleet.reboot.waitFor = lib.mkIf cfg.backup.enable [ "mongodump.service" ];

    systemd.services.mongodump = lib.mkIf cfg.backup.enable {
      description = "mongodump of kinowo's database, with rotation";
      # Not `requires`: a dump attempted while mongod is down should FAIL and be seen, not be
      # skipped silently by a dependency that never became active.
      after = [ "mongodb.service" ];
      unitConfig.RequiresMountsFor = [ cfg.backup.directory ];
      serviceConfig = {
        Type = "oneshot";
        User = "mongodb";
        Group = "mongodb";
        ExecStart = mongodumpScript;
        # `+` -- run this one as root, ignoring User= above. See publishDumpMetrics's own comment.
        ExecStartPost = "+${publishDumpMetrics}";
        # A dump that runs into the working day is worse than one that did not run: it competes
        # with live traffic for the same disk. Two hours is generous for this corpus; if it is ever
        # hit, the answer is to look at why, not to raise it.
        TimeoutStartSec = "2h";
        # Below mongod, on both axes. The dump is the thing that yields when the two collide --
        # serving the site matters more than last night's copy being finished by 04:00.
        Nice = 10;
        IOSchedulingClass = "idle";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.backup.directory cfg.backup.textfileDirectory ];
      };
    };

    systemd.timers.mongodump = lib.mkIf cfg.backup.enable {
      description = "Nightly mongodump";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = cfg.backup.onCalendar;
        RandomizedDelaySec = "20m";
        # A MISSED RUN IS RUN LATE RATHER THAN SKIPPED. A machine that was down at 03:20 is exactly
        # the machine whose last dump is worth having.
        Persistent = true;
      };
    };
  };
}
