# mongod -- the whole of kinowo's state.
#
# WHAT THIS REPLACES. A self-hosted MongoDB running on Fly.io in region `arn`, reached by the web
# and worker apps over Fly's private 6PN network. During the migration this host joined the SAME
# 6PN as a WireGuard peer and mongod bound the tunnel address, so the applications' connection URI
# changed HOST and nothing else -- no TLS-on-the-public-internet, no IP allow-list, no bastion.
# EVERY CLIENT IS ON THE HETZNER PRIVATE NETWORK NOW (the app tiers became k3s pods on 2026-08-29),
# so the tunnel, its role and its bind address were all removed on 2026-09-04. `bindAddresses`
# below is loopback plus the private address, and nothing outside this fleet reaches mongod.
#
# ------------------------------------------------------------------------------------------------
# THE REPLICA SET IS MANDATORY. A STANDALONE mongod HERE BREAKS THE WEB TIER SILENTLY.
# ------------------------------------------------------------------------------------------------
#
# The application uses CHANGE STREAMS, and change streams are a replica-set feature: `watch()`
# against a standalone mongod does not degrade, it errors -- the server has no oplog to tail
# because replication was never enabled. What makes that dangerous rather than obvious is WHERE it
# lands. The read tier serves its projected read model out of memory; losing the change stream does
# not take the site down, it stops the site UPDATING. Pages keep rendering, health checks keep
# passing, and the content quietly ages until somebody notices yesterday's showtimes.
#
# So `replSetName` has NO default that could be dropped by accident, the assertion below refuses an
# empty one, and a single-node replica set is the minimum correct configuration for this host --
# not a step towards a "real" one. One member is enough for an oplog; more members would be about
# availability, which this fleet has not bought -- the database is a single point of failure, and
# it is on purpose for now.
#
# `rs.initiate()` IS DONE HERE, ONCE, AND ONLY WHERE `initiateReplicaSet` ALLOWS IT. This comment
# used to say it was not done here at all; `mongodb-init-replicaset` was added later and the note
# was not updated, which is worth stating because the two readings differ on exactly the dangerous
# case. Initiating writes a member's HOST NAME into the set's own config, so an automated initiate
# is one address change away from a set that believes in a member nothing can reach -- and, worse,
# an empty dbPath is indistinguishable from a never-initiated set, so a host built to JOIN an
# existing set will happily create a rival one instead. The unit therefore fires only when it finds
# `NotYetInitialized` AND this host is allowed to be an originator; see `initiateReplicaSet`.
#
# WHAT WATCHES THIS IS A SEPARATE ROLE, AND IT IS NOT OPTIONAL COLOUR. Nothing in this file can be
# asked whether mongod is PRIMARY or how much oplog window is left -- both come out of
# `replSetGetStatus` and `serverStatus`, which need a Mongo connection. roles/mongodb-exporter.nix
# is that connection, and it is what makes the silent failure described above (a member that is
# `active` and refuses writes, while the read tier serves stale content and looks healthy) into
# something an alert can see. A mongo-1 built without it has a database nothing is really watching.
#
# ------------------------------------------------------------------------------------------------
# HETZNER'S SERVER BACKUPS DO NOT COVER ATTACHED VOLUMES. THAT IS WHY THE TIMER BELOW EXISTS.
# ------------------------------------------------------------------------------------------------
#
# A Hetzner Cloud server backup images the server's own disk. A Volume attached to it is a separate
# product and is NOT in that image -- so on this host, where `dbPath` is the volume, the backup
# product covers the operating system (which Nix already describes completely and can rebuild in
# minutes) and covers NONE of the data (which nothing else has a copy of). Ticking "backups" in the
# Hetzner console and believing the database is protected is the exact shape of mistake this comment
# exists to prevent.
#
# WHAT THE TIMER DOES AND DOES NOT BUY, stated plainly so nobody over-trusts it: a local mongodump
# protects against a bad migration, a dropped collection, an application bug that corrupts
# documents -- the failures where the disk is fine and the DATA is wrong. On its own it does NOT
# protect against losing this machine, or against somebody who owns it: every copy it makes is
# here, so whoever can delete the database can delete the dumps too.
#
# THE OFF-BOX COPY CLOSES THAT, AND IT IS A PULL ON PURPOSE. monitoring-1 (roles/mongodb-offbox-
# backup.nix) copies the newest completed dump every morning and keeps its own N by count, logging
# in through `backup.offBoxPull` below: one account whose key can only run `rrsync -ro` over the
# dump directory. This host holds no credential for monitoring-1, so a compromise here cannot
# delete the off-box copies; a compromise there can read dumps it already has and change nothing
# here. mongodb.rules alerts on the off-box copy's age and on its metric's absence, beside the
# alerts on the local dump.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.mongodb;
  pullEnabled = cfg.backup.enable && cfg.backup.offBoxPull.authorizedKey != "";

  # ADDRESSES THIS ROLE IS WILLING TO BIND. The assertion below is the only thing standing between
  # a typo and a MongoDB on the public internet, so it is a whitelist of PREFIXES rather than a
  # blacklist of the public address: a blacklist has to be kept in step with whatever Hetzner hands
  # this machine next, and a whitelist does not.
  #
  # 172.16.0.0/12 IS DELIBERATELY NOT HERE, even though it is RFC1918. Matching it by string prefix
  # is the sloppy part of this trick -- "172.2" would admit the entirely public 172.200.0.0/16 --
  # and this fleet uses 10.20.0.0/24, so the range would buy nothing but a hole. If a host ever
  # needs it, add the sixteen exact prefixes (172.16. ... 172.31.), not a short one.
  #
  # `fd` covers fc00::/7 ULA, which is where Fly's 6PN `fdaa:` addresses live.
  privatePrefixes = [ "127." "10." "192.168." "fd" "::1" ];
  isPrivate = address: lib.any (p: lib.hasPrefix p address) privatePrefixes;

  # JSON IS VALID YAML, and mongod's config file is YAML. Generated rather than hand-written for
  # the reason the bitcashier prometheus role gives for the same choice: a hand-indented YAML
  # document assembled from options is one space away from a key mongod reads as something else,
  # and mongod's response to a key it does not recognise is to refuse to start -- which is at least
  # loud, unlike the nesting mistakes that leave a setting silently unset.
  mongodConf = (pkgs.formats.yaml { }).generate "mongod.conf" {
    storage = {
      dbPath = cfg.dbPath;
      wiredTiger.engineConfig.cacheSizeGB = cfg.wiredTigerCacheSizeGB;
    };

    systemLog = {
      destination = "file";
      path = "${cfg.logPath}";
      logAppend = true;
      # Not "syslog": the journal would then carry every slow-query line, and this box's journal is
      # also where a person looks for why mongod would not start. Separate files keep the second
      # question answerable while the first is noisy.
      logRotate = "reopen";
    };

    net = {
      port = cfg.port;
      # BOOTSTRAP MODE DROPS EVERY IPv6 ADDRESS AND KEEPS THE REST. With `authorization` off the
      # bind list IS the security boundary, so the window that removes authentication narrows to
      # what is reachable from this host alone. (The address it was written to drop was the Fly 6PN
      # tunnel's, the one route that reached outside this fleet; there is no such route now, and the
      # filter is kept because it costs nothing and the next one would need it.)
      #
      # IT CANNOT BE LOOPBACK-ONLY, WHICH WAS THE FIRST ATTEMPT AND DID NOT WORK. The replica-set
      # member is configured as `replSetMemberHost` (10.20.0.13 here), and a member that cannot bind
      # the address it is registered under does not recognise itself in the configuration: mongod
      # answers `InvalidReplicaSetConfig`, never becomes primary, and therefore accepts no writes --
      # so the restore the mode exists for cannot run at all.
      #
      # What remains reachable is the Hetzner private subnet, which contains only monitoring-1 and
      # k3s-worker-1. That is the honest cost of the window.
      bindIp =
        if cfg.bootstrapMode
        then lib.concatStringsSep "," (lib.filter (a: !lib.hasInfix ":" a) cfg.bindAddresses)
        else lib.concatStringsSep "," cfg.bindAddresses;

      # REQUIRED THE MOMENT AN IPv6 ADDRESS APPEARS IN `bindIp`, AND ITS ABSENCE IS NOT A WARNING.
      # mongod is IPv4-only unless told otherwise; asked to bind `fdaa:...` without this it fails
      # at startup rather than falling back. It mattered when the Fly 6PN tunnel address was in the
      # bind list -- 6PN is IPv6-only -- and it stays on so an IPv6 address can be added without
      # rediscovering this.
      ipv6 = true;
    };

    security = {
      # SCRAM-SHA-256. Set explicitly rather than left to the server default, because the default
      # has changed across major versions and this file is also the answer to "what authentication
      # does this database actually use?" -- a question that should not require starting the
      # server to answer.
      authorization = if cfg.bootstrapMode then "disabled" else "enabled";

      # INTERNAL CLUSTER AUTHENTICATION, WHICH A SINGLE-NODE REPLICA SET STILL REQUIRES. mongod
      # refuses to start with authorization enabled and a replSetName set unless internal member
      # auth is configured -- there is no "it's only one member" exemption. The keyFile is
      # therefore not optional plumbing for a future second member; it is a startup precondition
      # today. It must be 0400 and owned by the mongod user or mongod rejects it on permissions.
      # OMITTED IN BOOTSTRAP MODE, and it has to be: a keyFile switches authorization on by
      # implication, so leaving it set would silently defeat `authorization = "disabled"` above and
      # the restore would fail with an authentication error that pointed at nothing.
    } // lib.optionalAttrs (!cfg.bootstrapMode) {
      keyFile = cfg.keyFile;
    };

    replication = {
      replSetName = cfg.replSetName;

      # THE OPLOG IS THE CHANGE-STREAM BUFFER, which is why this is pinned rather than left to
      # mongod's default of 5% of free disk. A consumer that is disconnected for longer than the
      # oplog WINDOW cannot resume from its stored token -- it gets ChangeStreamHistoryLost and has
      # to fall back to a full re-read, which for this application is the expensive path it keeps a
      # resume token to avoid. The default couples that window to whatever free space happens to be
      # on the volume, so it SHRINKS exactly as the database grows: the window is narrowest at the
      # moment a full re-read costs the most. Sizing it here makes the window a property of this
      # file, and a deploy or a worker restart that outlasts it is then a number somebody can look
      # at rather than a surprise.
      oplogSizeMB = cfg.oplogSizeMB;
    };

    # setParameter/diagnostics are deliberately left at their defaults. Nothing here has measured a
    # reason to change them, and a tuning knob set "because it seemed better" is indistinguishable
    # later from one set for a reason nobody wrote down.
  };

in
{
  imports = [ ./mongodb-options.nix ./mongodb-backup.nix ./mongodb-logrotate.nix ];

  config = lib.mkIf cfg.enable {
    # MongoDB IS UNFREE (SSPL) AND NIXPKGS REFUSES IT BY DEFAULT. Allowed by PREDICATE, matching only
    # the mongodb package this role actually uses, rather than by the blanket
    # `nixpkgs.config.allowUnfree = true` that would be one character shorter: a blanket flag makes
    # every future unfree dependency arrive silently, and on a fleet whose hosts are rebuilt
    # automatically every 30 minutes the point of the refusal is that somebody had to type the name.
    #
    # Scoped to this role, so it applies on mongo-1 and to no other host.
    nixpkgs.config.allowUnfreePredicate = pkg:
      builtins.elem (lib.getName pkg) [ "mongodb" "mongodb-ce" ];

    assertions = [
      {
        assertion = cfg.replSetName != "";
        message = ''
          fleet.mongodb.replSetName is required. A standalone mongod has no oplog, so the
          application's change streams cannot start -- and the web tier keeps serving its projected
          read model from memory while it stops updating, so nothing looks broken.
        '';
      }
      {
        assertion = lib.all isPrivate cfg.bindAddresses;
        message = ''
          fleet.mongodb.bindAddresses contains an address outside loopback, RFC1918 and the ULA
          range: ${lib.concatStringsSep " " (lib.filter (a: !isPrivate a) cfg.bindAddresses)}.
          mongod must never listen on this machine's public address. Reach it over the private
          network.
        '';
      }
      {
        assertion = lib.any (a: lib.hasPrefix "127." a) cfg.bindAddresses;
        message = ''
          fleet.mongodb.bindAddresses must include 127.0.0.1: the mongodump timer connects over
          loopback so that a full copy of the database never crosses a wire, and dropping loopback
          would break the backup without touching anything the applications can see.
        '';
      }
    ];

    # THE TWO SECRETS THIS ROLE NEEDS, declared here rather than in the host file, so that enabling
    # the role is the whole of what it takes to have them -- a role whose secrets are declared
    # somewhere else is a role that half-starts on a new host and fails at mongod's permission
    # check rather than at evaluation.
    #
    # 0400 AND OWNED BY mongodb IS NOT TIDINESS FOR THE KEYFILE: mongod REFUSES TO START if the
    # replica-set key file is group- or world-readable. That check is a good one and it produces a
    # startup error that names permissions, so it is at least loud -- but only after a deploy.
    # restartUnits: mongod reads the key file once, at start. Without this a rotated key is written
    # and ignored until some unrelated restart (rotated 2026-10-11 after the laptop theft).
    sops.secrets."mongodb/keyfile" = { owner = "mongodb"; mode = "0400"; restartUnits = [ "mongodb.service" ]; };


    users.users.mongodb = {
      isSystemUser = true;
      group = "mongodb";
      home = cfg.dbPath;
      description = "MongoDB";
    };
    users.groups.mongodb = { };

    environment.etc."mongod.conf".source = mongodConf;

    # mongosh on the box. An operator asking the database what it thinks -- "is this actually a
    # replica set?", "what is the oplog window?" -- should not need to build a shell first.
    # `pkgs.mongosh` IS SEPARATE FROM BOTH OF THE OTHERS AND HAD TO BE ADDED. `mongodb-ce` ships
    # mongod and mongos; `mongodb-tools` ships mongodump/mongorestore/mongostat. Neither ships a
    # shell -- the comment above promised one for two commits while `mongosh: command not found`
    # was the actual answer on the box, discovered at the first thing an operator would do
    # (rs.initiate during the migration).
    environment.systemPackages = [ cfg.package cfg.toolsPackage pkgs.mongosh ];

    systemd.tmpfiles.rules = [
      "d ${builtins.dirOf cfg.logPath} 0750 mongodb mongodb -"

      # CLAIM THE DATA DIRECTORY. `dbPath` is a Hetzner Volume mounted at /var/lib/mongodb, and a
      # freshly formatted ext4 comes up owned by ROOT with nothing on it but lost+found. mongod runs
      # as `mongodb`, cannot write to its own dbPath, and exits 100.
      #
      # THE FAILURE IS NEARLY MUTE, WHICH IS WHY THIS IS SPELLED OUT. `systemLog.destination: file`
      # sends the explanation to mongod.log, so `journalctl -u mongodb` shows only a restart loop
      # and `status=100/n/a` with no cause -- the reason sits in a file nothing points you at. Hit
      # on mongo-1's first deploy, 2026-08-29.
      #
      # `d` and not `D`: it creates when absent and corrects ownership and mode when present, but
      # never empties. `D` would wipe the database on every boot.
      #
      # 0700, stricter than the log directory above, because the dump directory lives under it and a
      # database backup is exactly as sensitive as the database.
      "d ${cfg.dbPath} 0700 mongodb mongodb -"
      #
      # 0750 TO THE PULLER'S GROUP when an off-box puller is configured, and only then: that group
      # is the one account the forced command below runs as. mongodump writes 0755/0644 inside, so
      # the parent's mode is the whole of the gate -- which is why it is the parent that changes.
      (if pullEnabled
        then "d ${cfg.backup.directory} 0750 mongodb ${cfg.backup.offBoxPull.user} -"
        else "d ${cfg.backup.directory} 0700 mongodb mongodb -")
      # NOTHING HERE CREATES THE TEXTFILE DIRECTORY. modules/fleet/observability.nix owns it for
      # every publisher on the host at once, and a second `d` rule for the same path from a role
      # would be a second opinion about its mode that only one of them can win.
    ];

    # INITIATE THE REPLICA SET, ONCE, IF IT HAS NEVER BEEN INITIATED.
    #
    # This existed as a command an operator typed during the migration, which is the wrong place for
    # it: a rebuilt or replaced mongo-1 would come up with `authorization: enabled`, a replSetName,
    # and no set -- mongod running, accepting nothing, and change streams (which the web tier's
    # whole live-update path depends on) simply absent. That is a failure whose cause is a sentence
    # in a runbook nobody is reading at the time.
    #
    # STRICTLY IDEMPOTENT AND DELIBERATELY TIMID. It initiates only on the exact `NotYetInitialized`
    # code; ANY other outcome, including an already-initialised set, is a no-op success. It must
    # never reconfigure or re-initiate an existing set -- `rs.initiate` against a live set with data
    # is how a replica set loses its history -- so moving a member stays a manual `rs.reconfig`.
    #
    # It runs over LOOPBACK and relies on the localhost exception, which is what allows this at all
    # before any user exists.
    # NOT DURING A BOOTSTRAP RESTORE. Initiating a set while a dump of that set's own oplog and
    # users is being written into it is a race with nothing to gain: the restore brings the set
    # configuration it needs, and this unit runs on the deploy that turns bootstrap mode back off.
    systemd.services.mongodb-init-replicaset = lib.mkIf (!cfg.bootstrapMode && cfg.initiateReplicaSet) {
      description = "Initiate the MongoDB replica set if it has never been initiated";
      wantedBy = [ "multi-user.target" ];
      after = [ "mongodb.service" ];
      requires = [ "mongodb.service" ];

      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        User = "mongodb";
      };

      script = ''
        # mongod accepts connections a little after systemd calls the unit started, so wait rather
        # than racing it; a failure here would otherwise be a startup-ordering coin toss.
        for _ in $(seq 1 60); do
          if ${pkgs.mongosh}/bin/mongosh --host 127.0.0.1 --port ${toString cfg.port} \
               --quiet --eval 'db.adminCommand({ping: 1})' > /dev/null 2>&1; then
            break
          fi
          sleep 2
        done

        ${pkgs.mongosh}/bin/mongosh --host 127.0.0.1 --port ${toString cfg.port} --quiet --eval '
          try {
            const st = rs.status();
            print("replica set " + st.set + " already initialised (" + st.members.length + " member(s)); doing nothing");
          } catch (e) {
            if (e.codeName === "NotYetInitialized") {
              const r = rs.initiate({
                _id: "${cfg.replSetName}",
                members: [ { _id: 0, host: "${cfg.replSetMemberHost}" } ]
              });
              print("rs.initiate -> ok=" + r.ok);
            } else {
              // NOT a failure. An authenticated set answers rs.status() with Unauthorized, which is
              // proof it is initialised -- exiting non-zero there would leave a permanently red unit
              // on a perfectly healthy database.
              print("rs.status() said " + e.codeName + "; assuming initialised and doing nothing");
            }
          }
        '
      '';
    };

    systemd.services.mongodb = {
      description = "MongoDB (kinowo)";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];

      # THE VOLUME. Without this, a volume that fails to mount leaves mongod initialising a fresh,
      # empty database on the root disk -- which starts cleanly, passes every check, and serves an
      # empty site. See `dbPath`'s description.
      unitConfig.RequiresMountsFor = [ cfg.dbPath ];

      # THE CONFIG IS IN /etc AND THE UNIT DOES NOT CHANGE WHEN IT DOES. Activation replaces the
      # file, systemd sees an unchanged unit, and mongod keeps running with whatever it parsed at
      # its last start -- the closure hash advances and every signal says the change is live. This
      # is the same gap the bitcashier prometheus role documents at length; the fix is the same.
      #
      # A RESTART, NOT A RELOAD: mongod re-reads only a subset of its config on SIGHUP (log
      # rotation), and the settings that matter here -- bindIp, the cache size, the replica set --
      # are start-time only. A restart of the fleet's only database is not free, which is the
      # honest cost of putting the config in /etc: an unrelated activation that happens to touch
      # this file will bounce the database.
      restartTriggers = [ mongodConf ];

      serviceConfig = {
        User = "mongodb";
        Group = "mongodb";
        ExecStart = "${cfg.package}/bin/mongod --config /etc/mongod.conf";
        Restart = "on-failure";
        RestartSec = 10;

        # SIGTERM IS A CLEAN SHUTDOWN AND IT IS NOT INSTANT: mongod flushes its journal and its
        # dirty cache pages. Killing it mid-flush is survivable (that is what the journal is for)
        # but costs a recovery on start, so it is given room. 300s rather than systemd's 90s
        # default, for the same reason the bitcashier prometheus role widens its own.
        KillSignal = "SIGTERM";
        TimeoutStopSec = 300;

        # THE DATABASE IS THIS FLEET'S POINT. It should not be the process the kernel picks when
        # something else on the box goes wrong -- and note that this does NOT license an unpinned
        # cache: OOMScoreAdjust changes WHO gets killed, `wiredTigerCacheSizeGB` changes WHETHER
        # anyone does. The cache pin is the fix; this is a tiebreak.
        OOMScoreAdjust = -500;

        # NO MemoryMax. A hard cgroup limit turns memory pressure into the kernel killing mongod --
        # which is precisely the failure this role is built around avoiding. The lever that bounds
        # mongod's memory is the cache size, applied inside the process where it can be respected
        # rather than outside it where it can only be enforced.

        # mongod holds a file per collection and per index, plus a connection each. The distro
        # default of 1024 is reached by an ordinary working set, and what it produces is a
        # confusing "too many open files" under load rather than at start.
        LimitNOFILE = 64000;

        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.dbPath (builtins.dirOf cfg.logPath) ];
      };
    };

    # THE FIREWALL IS NOT WRITTEN HERE, AND THAT IS THIS FLEET'S CONVENTION RATHER THAN AN OMISSION.
    #
    # `fleet.firewall.mongo = true;` in the host file opens 27017 on the private interface, and
    # modules/fleet/firewall.nix is where every port this fleet opens is listed together -- its own
    # header argues, correctly, that a port number in a host file is unreviewable while a named
    # intent is not. A role opening the port as well would be a second, invisible source of the
    # same rule.
    #
    # THE EXPORTER'S PORT IS OPENED ELSEWHERE. roles/mongodb-exporter.nix appends 9216 to
    # `fleet.firewall.privateTCPPorts` from its own file, for the same reason: a role states the
    # port it needs, and firewall.nix decides what that means.
    #
    # NOTE THAT THE BIND LIST IS NOT A SUBSTITUTE FOR EITHER. Binding decides what this process
    # listens on; the firewall decides what the kernel delivers. The assertion above is what makes
    # the first impossible to get wrong, and firewall.nix's own comment on `fleet.firewall.mongo`
    # says the rule is what survives a mongod misconfigured to bind 0.0.0.0.
  };
}
