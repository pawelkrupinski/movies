# fleet.mongodb.* option declarations and the pinned server release, split out of mongodb.nix by concept
# (the behaviour stays in ./mongodb.nix, ./mongodb-backup.nix and ./mongodb-logrotate.nix).
{ config, lib, pkgs, ... }:

let
  # THE SERVER RELEASE, ahead of nixpkgs. nixpkgs' mongodb-ce tracks the 8.2 minor line
  # (its updateScript selects `r8.2*` tags), but 8.2 is on MongoDB's MINOR-release track, and
  # a minor release stops receiving patches the moment the next one ships: 8.3 is out, so
  # 8.2 is unpatched. The derivation is a repack of MongoDB's own tarball, so the override is
  # a version and four hashes -- nothing is built. When nixpkgs catches up, drop this and go
  # back to `pkgs.mongodb-ce`. MongoServerVersionParitySpec reads this literal and holds the
  # CI/local `mongo:<tag>` containers to it.
  mongodbVersion = "9.0.9";
  mongodbCe = pkgs.mongodb-ce.overrideAttrs (finalAttrs: previous: {
    version = mongodbVersion;
    __intentionallyOverridingVersion = true;
    passthru = previous.passthru // {
      sources = {
        "x86_64-linux" = pkgs.fetchurl {
          url = "https://fastdl.mongodb.org/linux/mongodb-linux-x86_64-ubuntu2404-${mongodbVersion}.tgz";
          hash = "sha256-QBSneLPYqcv6ENRCMJ6B/FlavZJN3rZeVafnsNtO3lk=";
        };
        "aarch64-linux" = pkgs.fetchurl {
          url = "https://fastdl.mongodb.org/linux/mongodb-linux-aarch64-ubuntu2404-${mongodbVersion}.tgz";
          hash = "sha256-zTZMUY5GOnsTlG+/hzhODf84aj2UpolmG0iu65e3AHE=";
        };
        "x86_64-darwin" = pkgs.fetchurl {
          url = "https://fastdl.mongodb.org/osx/mongodb-macos-x86_64-${mongodbVersion}.tgz";
          hash = "sha256-3nf1UCsrcjzAUhSvUlAk9Pllo2Nwg9NNqPiyr3sRH7c=";
        };
        "aarch64-darwin" = pkgs.fetchurl {
          url = "https://fastdl.mongodb.org/osx/mongodb-macos-arm64-${mongodbVersion}.tgz";
          hash = "sha256-fVbiHi8bxVV7qsVLrrd+5DiG9CAd/2in8gIXi2cUWnw=";
        };
      };
    };
  });
in
{
  options.fleet.mongodb = {
    enable = lib.mkEnableOption "mongod, kinowo's database";

    package = lib.mkOption {
      type = lib.types.package;
      default = mongodbCe;
      defaultText = "pkgs.mongodb-ce overridden to mongodbVersion";
      description = ''
        THE SERVER. Named as an option and not taken implicitly because a MongoDB MAJOR VERSION IS A
        ONE-WAY DOOR: the server upgrades the data files on first start and an older binary will not
        read them back. A rollback of this host's closure is therefore NOT a rollback of the
        database, which is the one place where NixOS's usual "switch back to the last generation"
        answer does not hold.

        8.3 SINCE 2026-09-27, an in-place binary upgrade from 8.2.11 (the one supported step: minor
        releases cannot be skipped); 8.3.13 since 2026-10-24. The FEATURE COMPATIBILITY VERSION was
        raised to 8.3 by hand on 2026-10-24, after a fresh dump was pulled off the box and verified: from
        then on an 8.2 binary can NO LONGER open these data files, so going back below 8.3 means
        restoring a dump, not switching to an older generation. The next minor bumps the FCV the same
        way: binary first, FCV by hand later, behind a verified off-box dump.

        9.0 DECLARED SINCE 2026-12-30 (9.0.9; CI and the local scripts run it from then on): the in-place
        step from FCV 8.3 is MongoDB's supported path (9.0-upgrade-replica-set), rehearsed that day on a
        copy of the local prod mirror -- 8.3.17's data files opened by 9.0.9 at FCV 8.3, 130 collections
        valid, counts and indexes unchanged, FCV 9.0 then raised cleanly. mongod is a neverDisturb unit,
        so the owner applies it (`infra/bin/deploy mongo-1 --apply`) behind a fresh off-box dump, and
        raises the FCV to 9.0 by hand after a burn-in; until then 8.3.18 binaries can still open the
        data files. Never 9.0.0-9.0.8 (SERVER-136961, a crash on restart after an unclean shutdown).

        WAS LATEST (mongodb-ce, 8.2.11) BY DECISION, migrating from the Fly instance's 7.0.39. This is
        the cheap moment to make that jump and the migration is the right vehicle for it: the move
        is a LOGICAL one -- mongodump on the old server, mongorestore into this one -- so 8.2 builds
        its own data files from BSON rather than upgrading 7.0's in place. That is the supported
        path across major versions, and it skips the 7.0 -> 8.0 -> 8.2 in-place ladder entirely.
        Doing it later, once this host holds the live database, would mean exactly that ladder.

        WHAT IT COSTS, and it is the reason this was pinned to 7.0 until asked otherwise: the Fly
        rollback now points at an OLDER server (7.0.39) than the data has passed through. Rolling
        back is still safe, because the Fly instance keeps its own untouched data files and is never
        written to by this migration -- but it is a rollback to the OLD DATA, not to the new data on
        an old server. Anything written here after cutover does not exist over there.
      '';
    };

    toolsPackage = lib.mkOption {
      type = lib.types.package;
      default = pkgs.mongodb-tools;
      defaultText = "pkgs.mongodb-tools";
      description = "mongodump/mongorestore. Versioned separately from the server by upstream.";
    };

    port = lib.mkOption { type = lib.types.port; default = 27017; };

    dbPath = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/mongodb";
      description = ''
        The data directory, which IS the attached volume's mountpoint.

        THE HAZARD IS THE SAME ONE THE BITCASHIER PROMETHEUS ROLE RECORDS FOR ITS TSDB: a volume
        mounted with `nofail` that fails to mount leaves an empty directory on the root disk, and
        mongod will happily initialise a brand-new empty database in it. The service below carries
        `RequiresMountsFor` for exactly that reason -- an empty database that starts cleanly is
        worse than a service that refuses to.
      '';
    };

    logPath = lib.mkOption { type = lib.types.str; default = "/var/log/mongodb/mongod.log"; };

    keyFile = lib.mkOption {
      type = lib.types.str;
      default = config.sops.secrets."mongodb/keyfile".path;
      defaultText = ''config.sops.secrets."mongodb/keyfile".path'';
      description = ''
        Path to the replica-set key file, from sops-nix. A PATH, NEVER A VALUE -- it is a shared
        secret that authenticates a member into the set, and a value here would be written into the
        world-readable Nix store by the config generator above.
      '';
    };

    bootstrapMode = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        A DELIBERATE, TEMPORARY HOLE FOR RESTORING A DUMP THAT CONTAINS THE USERS THEMSELVES.

        When true, mongod runs with `authorization` OFF, no keyFile, and bound to 127.0.0.1 ONLY --
        not the private address, not the WireGuard tunnel. It is narrower than normal operation in
        every respect except authentication.

        WHY IT HAS TO EXIST. Migrating from the Fly instance means restoring `admin.system.users`,
        because that is the only way to carry credentials across exactly -- and one of the four
        accounts (`convergence_ci`, used by the convergence CI job) has a password that exists
        nowhere this repository can read. Recreating users by hand would silently drop it. But a
        restore cannot write admin.system.users while authenticated as a user defined in it, and the
        localhost exception permits creating the first user and nothing else. So the only honest
        path is a window with auth off.

        WHY LOOPBACK-ONLY MATTERS MORE THAN THE AUTH FLAG. With auth off, the bind list IS the
        security boundary. Dropping to 127.0.0.1 means the only way to reach the database during the
        window is an SSH session on the host itself -- strictly narrower than the authenticated
        configuration, which is reachable from anywhere on the private network.

        IT IS NOT A MODE TO LEAVE ON. It is set for one deploy, the restore is run, and it is turned
        off in the next -- and because it also unbinds the addresses the application uses, a host
        left in it cannot serve traffic at all. That is intentional: the failure of forgetting is
        loud and immediate rather than silent and permanent.
      '';
    };

    replSetMemberHost = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1:27017";
      description = ''
        The `host` this node records for itself in the replica-set configuration.

        THE PRIVATE ADDRESS, NEVER A TUNNEL'S. A member has to be able to reach itself to hold an
        election, so naming a tunnel address would make the DATABASE depend on that tunnel: a
        network problem on the far side would stop mongod being primary rather than merely stop the
        far side reaching it. (Written when the far side was Fly's 6PN.) The application connects
        with `directConnection=true`, which bypasses replica-set discovery altogether, so no client
        ever resolves this value.

        CHANGING IT AFTER INITIATION DOES NOTHING. The initiator below only ever runs on a set that
        has never been initiated; moving a live member is `rs.reconfig`, by hand, deliberately.
      '';
    };

    initiateReplicaSet = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Whether this host may CREATE the replica set if it finds itself uninitiated.

        TRUE IS RIGHT FOR THE FIRST HOST AND WRONG FOR EVERY LATER ONE, which is the whole reason
        this option exists. `mongodb-init-replicaset` below reacts to `NotYetInitialized` by calling
        `rs.initiate()` — correct on the machine that is bringing the set into being, and actively
        destructive on a machine that was built to JOIN an existing set: an empty dbPath answers
        `NotYetInitialized` too, so the new host quietly gives itself its OWN one-member set, with
        the same name, its own history, and no relationship to the real one.

        THE FAILURE IS NOT LOUD. Both machines then report a healthy `rs0` with themselves as
        PRIMARY, every unit is green, and the only symptom is that `rs.add()` from the real primary
        fails with a message about configuration versions rather than about the real problem. It was
        found while planning the nbg1 -> fsn1 database move on 2026-09-01, where the new member is
        meant to receive the corpus by initial sync.

        SET IT FALSE ON ANY HOST THAT WILL BE ADDED TO AN EXISTING SET, and let the current primary
        do the adding — `infra/ansible/playbooks/migrate-mongo-replica.yml` is that procedure, and
        it refuses to run against a target that ignored this.
      '';
    };

    replSetName = lib.mkOption {
      type = lib.types.str;
      description = ''
        The replica set's name. NO DEFAULT, deliberately: see the module header. This is what gives
        the server an oplog, and the oplog is what makes the application's change streams work at
        all. It is also written into the set's own persisted config by `rs.initiate()`, so changing
        it later is not an edit, it is a new replica set.
      '';
    };

    oplogSizeMB = lib.mkOption {
      type = lib.types.int;
      default = 1024;
      description = ''
        1 GB, AND THE NUMBER IS SET BY THE DISK RATHER THAN BY THE WORKLOAD. It was 4096 -- a
        deliberate over-provision of the change-stream resume window, on the assumption of a volume
        where four gigabytes is cheap. The volume is 5GB, so four of them is not cheap, it is most
        of the disk.

        WHAT THE OPLOG BUYS, so the trade is legible: it is the window a disconnected change-stream
        consumer can resume from with its token. Past the end of it, the worker cannot resume and
        falls back to a full re-read -- which is not data loss, but is this application's expensive
        path. A smaller oplog is a SHORTER OUTAGE THIS SURVIVES GRACEFULLY: hours at 4GB, and
        proportionally less here.

        1GB is still very large next to a 70MB database, so the real window will be long. But it is
        now bounded by a guess rather than measured. The way to revise it is
        `db.getReplicationInfo().timeDiff` under normal write load, compared against the longest
        worker outage worth surviving -- and if that argues for more, the volume grows first (a
        Hetzner volume grows in place; see terraform/server.mongo.tf).
      '';
    };

    wiredTigerCacheSizeGB = lib.mkOption {
      type = lib.types.float;
      default = 1.0;
      description = ''
        THE WIREDTIGER CACHE, PINNED. THIS FLEET HAS BEEN OOM-KILLED BY AN UNPINNED ONE BEFORE, and
        that is the whole reason this option exists rather than being left to the server.

        WHY THE DEFAULT IS THE TRAP. Left alone, WiredTiger sizes its cache as roughly half of
        (RAM - 1 GB) -- about 1.5 GB on this 4 GB cx23 -- and that is only the cache: the server's
        own connection, index and aggregation memory sits ON TOP of it, as does everything else on
        the box. The kernel does not reclaim the cache under pressure the way it reclaims page
        cache, so the machine walks up to the OOM killer instead of slowing down, and what it kills
        is the largest process, which is mongod. The failure is a database that disappears
        mid-transaction, not one that gets slow first.

        1 GB ON A 4 GB BOX leaves roughly: 1 GB cache, ~1 GB for mongod's non-cache working set,
        and ~2 GB for the operating system, the page cache that WiredTiger's compressed blocks are
        read through, and headroom for a mongodump running alongside the server. Raise it only
        together with the machine's RAM, and never to "half the box" -- that is the number that
        produced the kill.
      '';
    };

    bindAddresses = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      description = ''
        EXACTLY WHERE mongod LISTENS, and the most consequential list in this file.

        THREE ADDRESSES AND NO MORE: loopback (for `mongosh` on the box and for the dump timer),
        this host's PRIVATE Hetzner address (for everything else in this fleet -- the applications
        on k3s, monitoring, an exporter, an operator on the private network). It also carried a
        WireGuard tunnel address while the applications were on Fly. THE PUBLIC ADDRESS IS NEVER IN
        THIS LIST. An internet-facing mongod is a scanned-and-found-in-minutes proposition
        regardless of how good the password is, and the assertion below refuses any address outside
        the loopback, RFC1918 and ULA ranges rather than trusting review to catch it.

        BARE ADDRESSES, NO PREFIX LENGTHS, if a tunnel address is ever added back. A WireGuard
        address carries a prefix length because the kernel needs it to decide what is on-link;
        mongod's `bindIp` does not take one and will not start if given one, so the same address
        ends up written twice in two spellings.

        NOTE WHAT THIS IS NOT: it is not a firewall. The firewall rules below also exist, and
        neither one is redundant -- binding is what the process does, filtering is what the kernel
        does, and the pair is what survives one of them being edited by somebody in a hurry.
      '';
    };

    backup = {
      enable = lib.mkOption { type = lib.types.bool; default = true; };

      host = lib.mkOption {
        type = lib.types.str;
        default = "127.0.0.1";
        description = ''
          LOOPBACK, DELIBERATELY. The dump runs on this machine and has no reason to leave it -- and
          dumping over the tunnel or the private network would put a full copy of the database on a
          wire, every night, for nothing.
        '';
      };

      username = lib.mkOption {
        type = lib.types.str;
        default = "kinowo-backup";
        description = ''
          The dump's own user, which should hold `backup` AND NOTHING ELSE.

          A SEPARATE USER FROM THE APPLICATION'S, deliberately: the application's credential can
          write, and a backup job has no business holding a credential that can. It is on the
          command line rather than in the credentials file because it is not a secret and because
          the mongo tools' config file does not accept it -- see the template's own comment.

          THE USER IS NOT CREATED BY THIS ROLE. Creating it means a `db.createUser()` against a
          running mongod, which is a one-time build step alongside `rs.initiate()` (see the module
          header) and not something to attempt on every activation.
        '';
      };

      credentialsFile = lib.mkOption {
        type = lib.types.str;
        default = config.sops.templates."mongodump.conf".path;
        defaultText = ''config.sops.templates."mongodump.conf".path'';
        description = ''
          A mongodump `--config` YAML file (a `password:` key), rendered by sops-nix into /run.

          THE FILE FORM IS THE POINT: `--password` on the command line is visible in /proc to every
          local user for as long as the dump runs, and a nightly dump is a long time.
        '';
      };

      directory = lib.mkOption {
        type = lib.types.str;
        default = "/var/lib/mongodb-backups";
      # THE ROOT DISK, NOT THE DATA VOLUME, AND THAT IS THE WHOLE POINT OF THE TIMER.
      #
      # Hetzner's server backups cover the root disk and EXCLUDE attached volumes. mongod's data
      # lives on a volume, so it is outside them -- which is why this timer exists at all. Writing
      # the dump here puts it inside the nightly server backup, so the chain is:
      #
      #   mongod data       -> /var/lib/mongodb          volume, NOT in Hetzner's backups
      #   nightly mongodump -> /var/lib/mongodb-backups  root disk, IS in Hetzner's backups
      #
      # Moving this onto the volume "to keep database things together" would quietly break that:
      # the dump would then share a failure domain with the thing it is a copy of, and nothing off
      # this host would hold either. If you move it, mongo-1 needs a different off-host path first.
      #
      # It also means mongo-1 must keep `backups = true` in terraform/server.mongo.tf. Verified
      # enabled (window 22-02) on 2026-08-29.
        description = ''
          ON THE DATA VOLUME'S HOST, AND THAT IS STATED SO NOBODY MISTAKES IT FOR OFF-SITE. See the
          module header: this survives a bad migration, not a lost volume.

          Kept OUT of `dbPath` on purpose -- a dump written inside the data directory is a dump
          mongod scans, and a restore that copies it back in place is then ambiguous.
        '';
      };

      keep = lib.mkOption {
        type = lib.types.int;
        default = 7;
        description = ''
          How many dumps to retain, BY COUNT. Seven daily dumps is a week of logical history, which
          is the window in which a data bug is usually noticed. See the rotation comment in the
          script for why this is a count and not an age.
        '';
      };

      onCalendar = lib.mkOption {
        type = lib.types.str;
        default = "03:20";
        description = ''
          Nightly, in the quietest hour for a Polish-audience site. `RandomizedDelaySec` below
          spreads it, which matters only if this fleet ever grows a second database host -- stated
          now so it is not "fixed" later by somebody who reads a fixed time as more correct.
        '';
      };

      textfileDirectory = lib.mkOption {
        type = lib.types.str;
        default = config.fleet.observability.textfileDirectory;
        defaultText = "config.fleet.observability.textfileDirectory";
        description = ''
          Where the dump publishes its success timestamp for node_exporter to pick up.

          READ FROM THE FLEET OPTION RATHER THAN RESTATED, which is what makes the metric actually
          reach Prometheus: modules/fleet/observability.nix creates this directory AND passes it to
          node_exporter as `--collector.textfile.directory`, so the writer and the reader cannot
          disagree. A literal path here would be one rename away from a file written every night
          and read by nobody -- silent, which is why mongodb.rules alerts on the series being
          ABSENT as well as on it being stale.
        '';
      };

      # THE OFF-BOX COPY'S DOOR INTO THIS HOST. The copy itself is roles/mongodb-offbox-backup.nix,
      # on another machine; all this host does is let that machine READ the dump directory.
      offBoxPull = {
        authorizedKey = lib.mkOption {
          type = lib.types.str;
          default = "";
          description = ''
            The PUBLIC half of the puller's ssh key, one authorized_keys line WITHOUT options. The
            forced command and `restrict` are added here, so they cannot be left off at the call
            site -- the same shape as fleet.deployStaging.authorizedKey. Empty creates no account.

            WHAT THE KEY CAN DO, AND IT IS THE POINT OF THE DESIGN: run rsync as a SENDER over the
            dump directory and nothing else. `rrsync -ro` refuses any write or delete and confines
            every path to the directory; `restrict` takes away the pty, port, agent and X11
            forwarding. A compromised puller can read the dumps -- which it holds copies of anyway
            -- and cannot touch this host's. A compromised THIS host cannot reach the puller's copies
            at all, because nothing here holds a credential for that machine.

            Provisioned by infra/bin/provision-mongodb-offbox-key, which writes the private half
            into the puller's sops file and this half into nix/files/mongodb-offbox-pull.pub.
          '';
        };

        user = lib.mkOption {
          type = lib.types.str;
          default = "mongodb-offbox";
          description = ''
            The account the puller logs in as. Its group is given read on the dump directory
            (0750, below) and it is in no other group: the dumps are the only thing it can read
            that every local user cannot.
          '';
        };
      };
    };
  };
}
