# Local Mongo for dev — `/debug` mirror + web/worker playground

A single **native (Homebrew) single-node replica-set Mongo on `:28017`** backs
local development. It's a replica set (not a standalone) because both the
`/debug` live SSE view and the local web dev server read **change streams**,
which a standalone rejects (error 40573) — the same reason prod runs `--replSet
rs0`. One instance, two databases:

| DB           | Role | Written by |
|--------------|------|------------|
| `<prod db>_prod_mirror` | The `/debug` mirror — prod's data synced in, read-only locally. One per country: `kinowo_prod_mirror`, `kinowo_uk_prod_mirror`, `kinowo_de_prod_mirror` | `mirror.sh` tailers |
| `kinowo_local` | The local **web dev server**'s playground (its own change streams) | nothing by default (the worker runs only in the cluster) |

Why the mirror exists: everything `/debug` reads is otherwise a prod-tunnel
round-trip, and the tunnel charges **~110ms per round-trip** on top of queries
that themselves run in single-digit ms. Two shapes of pain follow. The corpus
table is a full `movies` scan (`movieRepo.findAll()`, 1200+ docs) that takes
**8–30s** and intermittently times out to an empty table. And expanding one row
costs three sequential reads — the row, its enrichment attempts, its rating
cadence — i.e. **~340ms of pure latency**. Against the LAN mirror the ping is
**~0.5ms**: the corpus lands in ~200ms and a row expand in single-digit ms.

**What's mirrored** — the collections `services.MongoCollections` marks mirrored, each with its rationale, written out
as `common/src/main/resources/debug-mirror-collections.json` for the sync (`mirror-targets.js` reads it;
`services.DebugMirror.Collections` derives the same set for the app). Adding one is one edit to the registry, then
`sbt 'worker/Test/runMain deploy.DebugMirrorList'` (`DebugMirrorListSpec` fails until the file is regenerated):

- **Collections:** `movies`, `screenings`, `movie_slots`,
  `enrichment_attempts`, `rating_cadence`, `web_movies`, `web_screenings` (plus
  `cinema_scrapes`, for replays) — exactly what a `/debug` load reads — and, for
  the identity review pages (`/debug/review`, `/debug/review/matchable`,
  `/debug/review/recent`), `identity_model_families` (the model's decisions),
  `identity_listings` (each venue's last scrape: catalogue ids, screenings),
  `venue_pages` (each listing's own film page), `tmdb_films` (the resolver's
  own TMDB record of each candidate film), `identity_family_answers` (the
  paths of each candidate's TMDB posters, filed beside their hashes) and `identity_traces` (each listing's
  evidence and every rule's refusal, read when a card's "Why" is opened); and, for
  `scripts/identity-slice --prod-mirror` alone, `identity_agreements` (the agreement stage's stored verdicts)
  and `identity_pins` (operator pins) — prod state no recording holds; and, for the scheduled
  white-cinema investigation (`docs/white-cinema-investigations.md`), `uptimeBuckets` (~24 h of
  15-minute scrape outcomes per service, the data `/uptime` classifies — the page itself is
  admin-gated) and `filmwebFallback` (each venue's fallback state, the `/uptime` fallback section:
  one document per venue that ever fell back — PL's own-site → Filmweb, UK chains → Flicks; the
  other countries hold none). A running mirror picks a newly
  listed collection up by itself: the tailers restart on the changed list and the
  staleness audit re-seeds a database missing one. A collection this list
  omits reads as permanently **empty**, not slowly-from-prod: the `/debug`
  country stacks read the mirror unconditionally. `MongoConnectionSpec` fails
  if the app reads one the file omits, holding each reader's own collection constant
  to it rather than a literal — which is how `web_movies` /
  `web_screenings` (a blank `/debug/readmodel` for every non-boot country) turned
  up missing.

  **Adding a collection re-seeds every mirror once.** A database missing the new
  collection is stale to the audit, and `seed.js` drops and refills EVERY listed
  collection, so each country's mirror takes one full re-copy at its next audit after
  the edit reaches the checkout the mirror service runs from (added `uptimeBuckets`
  2026-10-19: one full re-seed of all five, then steady tailing; prod upserts its
  buckets every 10 s, so expect a constant trickle of change events). Added
  `filmwebFallback` 2026-10-20: re-seeds only the databases whose prod collection has
  documents (PL; UK once Flicks has served a venue) — an empty one is never "missing". Size: one document per venue that
  ever fell back, history capped at 50 short strings (~6.5 KB worst case), so at most
  ~9 MB if every PL and UK venue (524 + 842) had fallen back, realistically a few hundred
  KB; the re-seed's cost is the corpus re-copy, not this collection.
- **Databases:** every `kinowo*` database the tunnel exposes, discovered at
  startup (override with `KINOWO_MIRROR_DBS`). So the navbar's country switch
  (`/debug?country=uk`) is LAN-fast too, not just the boot country.

`settings.MongoMirror.databaseFor` derives the same `_prod_mirror` names on the Scala
side, and `MongoConnectionSpec` fails if the two drift apart or if `/debug`
starts reading a collection the sync doesn't carry.

> One source of truth per collection. The tailers **replace** the mirrored
> collections from prod, so nothing else may write them — anything that writes
> locally goes to `kinowo_local`. That's the whole reason for the suffix.

## Tools that read the mirror: check its freshness first

`scripts/local-mirror/freshness [cc...]` says how current each country's mirror is, reading only the local
mirror (never prod): the sync moment (the cluster time of the last change its tailer applied, from the resume
token in `__mirror_state`), the lag behind the clock, and each mirrored collection's count and newest stamped
write. Exit 0 fresh, 3 not fresh (each reason WARNed), 2 no mirror. Every tool that reads the mirror calls it
first — `scripts/identity-slice --prod-mirror`, `scripts/listing-history`, `scripts/label-lookup`:

```
scripts/local-mirror/freshness        # all five countries, every collection
scripts/local-mirror/freshness uk --quiet --not-before 2026-10-13T07:35:22Z --max-lag-hours 6 --need identity_agreements
```

`--not-before` is the recording the caller will mix the mirror with; `--need` the collections it reads.

A WARN is not a refusal, and freshness is a moment's look: a seed can start the minute after it. A reader that runs
for minutes and compares two reads (`scripts/identity-what-if`'s base and head) pins itself to the **seed generation**
instead: `--generation` adds a `GENERATION <cc> <token>` line a country -- `seeding` while `<db>:seed` is set (a seed
in flight, or one that died and left a torn copy), `reseed-due` when `<db>`'s state is gone (the tailer lost its token),
else the last whole seed's `startAtOperationTime` as `<seconds>.<increment>`, which only `seed.js` rewrites (the tailer
`$set`s its resume token beside it). The what-if refuses to start on `seeding`/`reseed-due` and exits 2 (HARNESS ERROR)
when the token is not the same before its base, between its sides and after its head; its kept sides are keyed by it.
The seed generation ignores tailing, so `--generation` also prints `TAIL <cc> <position> <sync ms>` (the resume token of the
last change tailed, `none` before one, and its cluster time), and the what-if pins itself to both. Tailing never stops on its own, so the what-if
FENCES the tailer for its run (`fence-rule.js`): a file `~/.cache/kinowo/mirror-fence/<prod db>/what-if-<pid>`
(`KINOWO_MIRROR_FENCE_DIR`) reading `<expiry epoch seconds> run|linger`; `tail.js` holds each change unapplied while one
is in force, and `mirror.sh` holds its re-seed audit (the lag a fence causes is on purpose). A run's fence turns
`linger` (20 min, `KINOWO_WHAT_IF_FENCE_LINGER_MINUTES`) once that country's sides are read (or the run exits), so a rerun reads the same copy and its kept base.
A fence holds a change at most 6 h old (`run`) or 20 min old (`linger`; none while a what-if drains: its `drain` fence lifts every linger), and an expiry reads as at most 4 h past its
write. A what-if that finds the mirror more than 20 min behind (`KINOWO_WHAT_IF_DRAIN_MINUTES`) first waits for every
other run's fence to go and lets the tail drain its backlog, then fences: back-to-back what-ifs from many agents hold
the mirror at most that far behind plus the longest run in flight; a change that goes through anyway moves the tail
position, and the what-if refuses (exit 2). 2026-11-20, lane A3: a DE what-if moved a take that a write tailed between
its sides moved, its own base-vs-base control the same one, and a rerun none.
That is what lane C's 87k false "takes moved" (2026-11-19) was: freshness WARNed "a seed is in flight", exit 3, and the
what-if went on, since it stopped only on exit 2.

Not fresh means: synced more than `--max-lag-hours` ago, synced BEFORE `--not-before` (the reader would mix two
moments), a seed in flight (`<db>:seed` in `__mirror_state` — the copy is a fragment), or a `--need`ed
collection holding nothing (a collection newly added to `debug-mirror-collections.json` stays empty until the RUNNING
daemon's checkout has it — the launchd agent runs the root checkout, so `git pull` there — and its staleness
audit re-seeds). The rule is `freshness-rule.js`, asserted with
`mongosh --nodb --quiet --file staleness-rule.js --file freshness-rule.js --file freshness-rule-spec.js`.
`scripts/local-mirror/rules-test.sh` runs all four pure-rule specs (staleness, freshness, stream start, targets
digest) in one go, under Node (`nodb.js`) when there is no mongosh; CI runs it beside the other script self-tests.

## One-time setup

1. **Install the server** (you likely only have `mongosh` + tools):

   ```
   brew tap mongodb/brew
   brew install mongodb-community@7.0     # matches prod 7.0.x
   ```

2. **Point the web app's `/debug` at the mirror.** Export, in the shell that runs
   the web app (it is not a secret, so it never goes in the vault):

   ```
   export MONGODB_MOVIES_MIRROR_URI='mongodb://127.0.0.1:28017/kinowo_prod_mirror?directConnection=true'
   ```

   `mirror.sh` itself needs no setting for it: that is its default target
   (override with the same variable). The one secret it needs, prod's
   `MONGODB_URI`, comes from the Touch ID vault — when it is not in the
   environment, `mirror.sh` re-runs itself under `secrets run movies MONGODB_URI`
   (one Touch ID) and rewrites the vault's in-cluster address to the tunnel
   (`tunnel_uri` in `scripts/lib/mongo/prod_tunnel.py`). There is no `.env.local` any more.

3. **Check you can reach prod Mongo over ssh.** The tunnel is an ssh local
   forward, opened by `scripts/lib/mongo/prod_tunnel.py` — the single
   definition every prod-reaching local tool shares. It must work
   NON-INTERACTIVELY, because launchd has no terminal to answer a passphrase
   prompt with:

   ```
   ssh -o BatchMode=yes root@178.105.221.61 true      # must exit 0, silently
   ```

   Override the target with `KINOWO_MONGO_SSH=<user>@<host>` in the environment
   if the database is moved or a rescue host stands in.

4. **Start the mirror + sync** — either in a terminal (`scripts/local-mirror/mirror.sh`)
   or, better, as a login service (next section). It brings up the native Mongo
   via `start-local-mongo.sh` (writing a replica-set config to
   `$(brew --prefix)/etc/mongod.conf` and `rs.initiate()`-ing once), discovers
   prod's `kinowo*` databases, seeds each one's mirrored collections, then tails
   a change stream per database into them. One supervised tailer process per
   database — a change stream is per-database here (a deployment-wide one is
   `Unauthorized` for these credentials) and mongosh is single-threaded, so N
   databases means N children rather than one loop.

5. **Run the web app** (`sbt run`) and open `/debug` — it now reads the mirror.

When `MONGODB_MOVIES_MIRROR_URI` is unset, the app reads `movies` from prod
exactly as before, so the mirror is opt-in and prod is never affected.

## Run it as a service (no terminal to babysit)

Install `mirror.sh` as a **macOS launchd user agent** — starts at login,
restarts on failure:

```
scripts/local-mirror/service.sh install     # install + start (runs at login)
scripts/local-mirror/service.sh status      # show state + pid
scripts/local-mirror/service.sh logs        # tail the agent log
scripts/local-mirror/service.sh uninstall   # stop + remove the agent
```

The agent runs `service.sh agent`, which asks the Touch ID vault for
`MONGODB_URI` ONCE — a Touch ID dialog when the agent starts (at login, and on
`install`) — and then runs `mirror.sh`, restarting it whenever it exits with the
variable inherited. It does not let launchd restart `mirror.sh` directly: the
daemon exits on purpose to be restarted (a dead supervisor, its own code
changing), and each of those would otherwise raise a fresh dialog. If the
dialog is declined or times out, the agent waits 10 minutes before launchd
asks again. The secret lives only in that process's environment — never in the
plist or the log.

`mirror.sh` is a self-healing daemon: it brings up its **own**
ssh tunnel on a free local port of its own (27100-27899, its lock held by the tunnel keeper so no other
caller's tunnel takes it, and it adopts no forward another caller's lock holds: `scripts/lib/mongo/prod_tunnel.py`,
THE PORT LOCKS; a pinned `PROD_TUNNEL_PORT` -- e.g. `sbt run`'s -- is the shared forward it uses without a lock, never
fighting it), re-ensures the native
Mongo via `brew services` if it's stopped, re-seeds when a mirror is empty (while prod is not) **or
has drifted** (below), and reconnects the tunnel / change stream on every drop.
So a dropped tunnel, a stopped Mongo, or a stale resume token all recover on
their own instead of leaving `/debug` empty. The Mongo itself also restarts at
login (it's a `brew services` agent). `start-local-mongo.sh` asks `brew services`
for whichever `mongodb-community[@X.Y]` formula is installed, and when `brew
services` cannot start it falls back to `mongod --config $(brew --prefix)/etc/mongod.conf
--fork` (same config, but no restart at login) — both paths asserted against stubs by
`scripts/local-mirror/start_local_mongo_test.py`. Logs:
`~/Library/Logs/kinowo-local-mirror.log`, every line prefixed with its local
time (`2026-11-04T10:08:57+0100 [mirror] …` — `stamp_lines` in `log-path.sh`,
applied to all of an executed `mirror.sh`'s output, mongosh's raw stderr
included), trimmed to its last 2000 lines
whenever it passes 8MB (in place — launchd holds an append fd on it, so renaming
would strand the agent writing to the old inode). Prereqs: `MONGODB_URI` in the
Touch ID vault and non-interactive ssh to the Mongo host working.

## Running the web dev server locally (`kinowo_local`)

`scripts/dev-server.sh` points `web/run` at the native Mongo, using the
**`kinowo_local`** database so nothing it writes collides with the prod-synced
`kinowo_prod_mirror`:

```
MONGODB_URI=mongodb://127.0.0.1:28017/?directConnection=true
MONGODB_DB=kinowo_local
```

`kinowo_local` is a normal database on the same replica set, so web gets the
change streams it needs. `/debug` keeps reading the prod-synced
`kinowo_prod_mirror` (via `MONGODB_MOVIES_MIRROR_URI`). No worker runs locally,
so the rest of the site serves whatever read model `kinowo_local` already holds
(usually nothing). `/debug/readmodel?country=xx` lists each country's read model from
its `*_prod_mirror` instead.

## Review answers (`review_local.review_answers`)

The review pages' answers (Right / Wrong / Other film / None of these / Not a
film / Double bill / Undo) are written to the SAME local instance, in a database
of their own — `review_local`, collection `review_answers` — so a re-seed, which
drops and refills only the mirrored collections of the `*_prod_mirror`
databases, never touches them, and they never reach prod. One document per
answer; nothing is rewritten (an Undo is a newer answer). From a terminal:

```
sbt "web/runMain services.review.ReviewLabelsCli import <all-answers.json>"   # the hand-built pages' answers, once
sbt "web/runMain services.review.ReviewLabelsCli export"                      # → test/resources/fixtures/identity-judgements.tsv
sbt "web/runMain services.review.ReviewLabelsCli queue [50] [170]"            # the queue measured: listings the first answers settle
```

Each answer is written into the checkout's `test/resources/fixtures/identity-judgements.tsv` as it is given
(an Undo takes its rows back), as `review page: …` rows; commit the file to hand them to the refit and the
gates. `export` does the same for answers given while no page was writing the file; `GET /debug/review/answers`
lists the whole history as JSON.

The queue (`/debug/review`) lists the clusters an answer settles the most listings of first: every
unmatched cluster, and each pooled take or one prod serves otherwise than the model decided, by the
listings no label covers yet × the probability the resolver is wrong on them (1 − a take's confidence,
the best candidate's probability for a no-match, at least ½ where the stages disagree).

## How the mirror stays in sync

`mirror.sh` tails prod's `movies` change stream (`tail.js`) and applies every
insert/update/replace/delete to `kinowo_prod_mirror`, persisting a resume token locally so a
restart resumes without re-seeding. If the token ages out of prod's oplog
(rare), `tail.js` detects it (on stream open **or** first `getMore`) and exits 2,
and `mirror.sh` does a full re-seed.

- Force a fresh full copy: `scripts/local-mirror/mirror.sh --reseed`
- The initial seed is a zlib-compressed cursor copy over the tunnel (~50s for
  ~1300 docs); the continuous tailer is incremental and cheap.

### Number types are copied exactly

mongosh decodes a BSON double to a plain JS number and writes a whole one back
as **Int32**, so a copy that round-trips documents through JS turns prod's
`confidence: 1.0` into `1` (and a Long into an Int32 or a double). The prod
codecs the mirror's readers use (web's movieRepo, `/debug`, the review pages)
then fail with "Value expected to be of type DOUBLE is of unexpected type
INT32". Both copy paths therefore read with `promoteValues: false` — `seed.js`
on its `find()`, `tail.js` on its `watch()` — which keeps every number as its
BSON wrapper (`Double`, `Int32`, `Long`; `Decimal128` was never promoted) and
writes it back unchanged. `mirror-sync-test.sh` asserts each field's `$type`
after a seed and after a tailed insert and update.

A mirror seeded before that fix still holds Int32-mangled documents — the tailer
only rewrites the ones prod touches. To re-seed every mirrored database once,
plant the torn-seed mark the staleness gate already reads; the running service
re-seeds each database on its next audit (within minutes), with no restart:

```
mongosh "mongodb://127.0.0.1:28017/?directConnection=true" --quiet --eval '
  db.adminCommand({ listDatabases: 1, nameOnly: true }).databases
    .map(d => d.name).filter(n => n.endsWith("_prod_mirror"))
    .forEach(n => {
      const src = n.slice(0, -"_prod_mirror".length);
      db.getSiblingDB(n).__mirror_state.updateOne(
        { _id: src + ":seed" }, { $set: { incomplete: true } }, { upsert: true });
      print("re-seed queued: " + n);
    })'
```

Without the service running, `scripts/local-mirror/mirror.sh --reseed` does the
same in the foreground.

### The seed → tail handover — why "start from now" loses writes

A seed copies the mirrored collections **one at a time** and only then hands
over to the tailer, so there is a window — the rest of the copy — in which a
write to an already-copied collection belongs to neither. `seed.js` used to
clear the resume token on its way out and `tail.js` started *from now*, i.e.
from the moment the LAST collection finished, which made that window a permanent
hole. Nothing repaired it: the staleness gate above measures lag from
`updatedAt` (a delete carries none) and drift from `movies` only, so a stale row
in any other collection reads green forever.

Found 2026-08-29: a re-seed copied DE's `pending_movies` while three films were
still incubating, the staging fold deleted those rows during the copy's
remaining collections, and `/debug` showed three films **stuck in staging** that
prod had folded an hour earlier — three ghosts in UK too.

So `seed.js` now captures prod's `operationTime` **before** it reads the first
collection and persists it as the mirror's start point, and `tail.js` opens
there rather than at now (`stream-start.js` owns the choice: resume token first,
then the seed's time, then now). The cost is replaying the copy's own window,
which is free — every apply is idempotent (`replaceOne` upsert / `deleteOne`).

The decision is a pure function, asserted with no Mongo:

```
mongosh --nodb --quiet --file scripts/local-mirror/stream-start.js \
                       --file scripts/local-mirror/stream-start-spec.js
```

and the handover itself is asserted end-to-end against the local replica set —
seed, delete a row, start the tailer, and the mirror must still lose the row
(`mirror-sync-test.sh`, which also covers the ghost signal below; it needs the live :28017 replica set and
mongosh, so no CI job can run it and it is deliberately not named `*-test.sh` — run it by hand after touching
seed.js, tail.js or staleness.js):

```
scripts/local-mirror/mirror-sync-test.sh
```

### The staleness gate — why a mirror can't quietly rot

Resuming is only the right recovery while the saved token still tracks prod. A
tailer that crash-loops on a token it can never advance leaves a mirror that is
**non-empty and arbitrarily out of date**, and the old "re-seed only when
`movies` is empty" check called that healthy — so `/debug` served weeks-old data
with nothing to notice (found 2026-07-27: ~1000 restarts logged while `kinowo_uk`
sat at 406 of prod's 1555 movies).

So every supervision cycle asks `staleness.js` first, and re-seeds when any of
these trips — and asks again every ten minutes WHILE the tailer streams
(`AUDIT_POLLS`), because a healthy tailer never ends and the drift these catch
appears mid-stream, not at startup:

- **lag** — prod's newest `updatedAt` (across `movies` + `screenings`) minus the
  mirror's, over 30 minutes. Measured mirror-vs-prod, never against the wall
  clock, so an idle prod at 04:00 stays "fresh" at lag 0 rather than triggering
  a pointless re-seed every night.
- **count drift** — `movies` off by more than 2%. Deletes carry no `updatedAt`,
  so a mirror that missed only deletions keeps pace on lag while over-reporting.
- **documents prod deleted** — any mirrored collection where the MIRROR holds
  more rows than prod. The two signals above read `movies` alone, at a ratio
  three stray rows never reach, so a missed delete anywhere else was invisible:
  three folded DE films sat in the mirror's `pending_movies` while `/debug`
  showed them stuck in staging (2026-08-29). An excess only counts once it has
  STOOD for 15 minutes — a single sample cannot tell a missed delete from a
  mirror still catching up, and measured on prod, UK showed an excess with lag
  reading 0ms that was gone on the next run (the read-model projector rewrites a
  collection by deleting and re-inserting, and the two counts are a round-trip
  apart). The gate keeps its own note of when each collection was first seen
  ahead, drops the ones that come back into line, and a seed clears it.
- **a torn snapshot** — the previous seed left its unfinished mark behind.
  `seed.js` copies collection by collection, dropping each before refilling it,
  so a seed killed partway leaves `movies` (copied first) complete and current
  while a later collection is empty or truncated: lag, drift and the
  missing-collection check all read healthy on a mirror that is a fragment. The
  mark is the only thing that sees it (found 2026-08-04: `/debug` listing 934
  films with **zero cinemas apiece** because `movie_slots` had been dropped and
  never refilled).

A check that itself fails (tunnel blip) means *tail anyway* and re-judge next
cycle — a broken gate must never block the sync. The thresholds live in
`staleness-rule.js` as a pure function, asserted with no Mongo at all:

```
mongosh --nodb --quiet --file scripts/local-mirror/staleness-rule.js \
                       --file scripts/local-mirror/staleness-rule-spec.js
```

### The page states its own age

Every gate above is the sync judging itself, and a sync that has stopped judges
nothing. Whatever the cause, the visible result is the same: `/debug` renders a
SNAPSHOT — right-looking numbers, a live-looking page, silently hours or days
behind. It has been mistaken for a data bug three times, most recently on
2026-08-30, when a frozen mirror made `/debug/cadence?country=us` show nothing
but the 2h base interval (the copy had stopped during that country's FIRST HOUR
of rating checks, before any film had backed off) and read as a cadence bug.

So the debug navbar carries the age of what it is showing — the newest
`updatedAt` across that country's mirrored `movies` + `screenings`
(`controllers.MirrorFreshness`, read per page load; ~12–26ms against the loopback
Mongo). Past the same 30 minutes the re-seed gate uses, it turns amber and says
`⚠ mirror 26h behind` instead of `mirror 12s behind`. Nothing is rendered in
prod, where the pages read the source and there is no copy to be behind.

### Picking up its own code

The tailers re-read the `.js` files each time one starts, but the supervisor is
a long-lived bash process holding the command lines it was written with — so a
`git pull` lands half-applied: new scripts, old invocations. That is not
hypothetical: the commit that added `stream-start.js` to the tailer's `--file`
list left the running daemon launching `tail.js` without it, which then died on
an undefined function every time, and only a human noticed.

So the supervisor digests the files it actually executes — derived from its own
`$HERE/...` references, so a `--file` added later is covered without anyone
remembering, and editing a spec or this README churns nothing — and exits when
that digest changes. launchd (`KeepAlive`) brings it straight back on the new
code; its EXIT trap takes the tailers down on the way out, so nothing is
orphaned alongside the replacement.

### How the tunnel reaches prod — and why a TCP probe isn't enough

Prod Mongo used to be the Fly app `kinowo-mongo`, reached with
`flyctl proxy 27017:27017`. On **2026-08-29** it moved to the Hetzner host
`mongo-1`, and the Fly machine is now **stopped**. `mongod` there listens on
`127.0.0.1`, on `10.20.0.10` (a private Hetzner subnet no laptop can route to)
and, in the Fly era, on a Fly 6PN WireGuard address (how the Fly apps reached it; the host has moved since — see `infra/ansible/inventory`) — so from a
laptop the only way in is ssh, and the only far-side address that answers inside
that session is the loopback one:

```
ssh -N -L 27017:127.0.0.1:27017 root@178.105.221.61
```

That is a **drop-in** for what `flyctl proxy` published on the same port, which
is why nothing downstream changed: `seed.js`, `tail.js`, `staleness.js`,
`mongodump`, `mongorestore` and the app's own `MONGODB_URI` all still dial
`127.0.0.1:27017`. Dumping on `mongo-1` and streaming the result back would not
work here anyway — the mirror's steady state is `tail.js` holding a **change
stream** open for days, which is a live cursor, not a dump.

All of it lives in **`scripts/lib/mongo/prod_tunnel.py`**: the daemon (`mirror.py`) uses it as a library, the shell and Python
tools through its `run` and `with` commands (`../with-prod-mongo.sh`, `identity_capture.py`, `identity_calibrate.py`).
`prod-tunnel.sh` keeps only the URI rewrite and `mongosh_at` for shell; the old shell forward is frozen as
`prod-tunnel.sh-legacy`, behind `KINOWO_PROD_TUNNEL_LEGACY=1`, until five real uses of the Python have passed.
Before, those scripts carried their own copies of the same `nc -z || flyctl proxy`
block, and a move like this had to find every one of them — the copy that got
missed would go on dialling a stopped machine and fail like a network blip
rather than a wrong destination.

**The health check is an authenticated `ping`, not `nc -z`.** That is the
lesson the cutover taught: a `flyctl proxy` left running from before the move
kept *accepting* connections on `:27017` while the machine behind it was
stopped, so every supervision cycle read "tunnel healthy" and every change
stream then died with `ECONNRESET` — 420 in a row in the log, with nothing
naming the tunnel as the cause. A liveness check a dead backend passes is worse
than none, because it routes the failure somewhere it can't be diagnosed. When
the port is held by a process that isn't ours and prod doesn't answer through
it, the scripts say so and stop rather than killing a tunnel that may be
someone's `sbt run` — find the holder with `lsof -nP -iTCP:27017 -sTCP:LISTEN` and stop that one
process by its pid (never `pkill -f` by pattern: other agents' processes match it too).

The tunnel is also `ExitOnForwardFailure=yes` (ssh otherwise holds a session
open with *no* forward when the local bind fails, which reads as live and fails
later), `BatchMode=yes` (launchd has nobody to answer a passphrase prompt) and
`ServerAliveInterval=15` (a slept laptop leaves a half-open session that
neither errors nor carries data). Only a tunnel the script *started* is ever
killed, and it is killed on every exit path — no strays.

**One owner.** The forward belongs to the tunnel keeper (`mirror_keeper.py`), a single child
process of the daemon; the per-database supervisors only ask whether prod answers
and wait, logging once when it goes and once when it is back.
Until 2026-11-04 every supervisor (re)opened the shared forward when its own
probe missed — one slow ping on a swapping laptop killed the tunnel the others
were streaming through, and a supervisor that died left its ssh as an orphan
(12,042 opens in the log). The keeper probes every `KINOWO_MIRROR_TUNNEL_POLL`
seconds (30), keeps a forward whose ssh is still alive through
`KINOWO_MIRROR_TUNNEL_MISSES` (3) missed probes in a row before replacing it,
and backs off to `KINOWO_MIRROR_TUNNEL_MAX_BACKOFF` (300 s) while prod cannot be
reached at all. An ssh that exits at once is logged with its exit code (255:
connection or login failure).

### Recovery paths are the daemon — so they're tested

The daemon (`mirror.py`; `mirror.sh` is its thin exec) runs each database's
supervisor (`mirror_supervisor.py`) as a **child process**, and a failing step
in one must recover on the next cycle, never end it: when the shell daemon let
a bare non-zero end a supervisor (2026-08-02, a dropped tunnel mid-seed) all
three died at once and the mirror sat frozen mid-seed for two days, and when
each drift verdict ended its supervisor the whole mirror restarted 570 times
(by 2026-11-04). A failed seed, a tailer ending, a hung or failing staleness
check, a down tunnel or a stopped Mongo is a cycle to retry. The shape is
asserted black-box, through the daemon's command line with fake mongosh, ssh,
sleep and ps — no Mongo, no tunnel:

```
scripts/local-mirror/mirror_test.py
scripts/local-mirror/mirror_supervision_test.py
scripts/local-mirror/mirror_tunnel_test.py
```

(three files run side by side; the fake daemon and its fixtures are in `mirror_test.py`)

It covers the tunnel too: that a dead backend does not read as healthy, that a
tunnel held by another process is never adopted or killed, and that the ssh
target defaults to `mongo-1` and is overridable (and `prod_tunnel_test.py` the
same for the `run` / `with` commands, `prod-tunnel-test.sh` for the frozen shell).

Wrapping every fallible step is not enough on its own: it makes a supervisor
*likely* to survive, and the parent's `wait` still cannot tell a dead one from a
busy one (the log rotator and the targets poller never end, so `wait` never
returns). The tunnel dropping wedged the daemon again on 2026-08-30 — a live
pid, KeepAlive never firing, /debug a day behind. So the parent watches its
supervisors (every `KINOWO_MIRROR_LIVENESS_POLL`
seconds) and takes the whole process down as soon as one is gone; launchd starts
a clean one. `launchctl kickstart -k gui/$(id -u)/pl.kinowo.local-mirror` stays
the manual lever, but a wedge no longer needs it.

The other direction is covered too: a parent that dies **without** running its
exit trap (SIGKILL, a crash) used to leave its children running — a supervisor
from a 2026-10-23 run tailed on for 12 days beside the launchd one. Every
child process (the supervisors, the tunnel keeper) checks whether its parent
is gone each poll and exits, the supervisor taking its tailer and
the keeper closing its forward on the way.

For what older code (or a SIGKILL mid-poll) already left behind, the parent
also **sweeps** at startup and on every 5-minute log-rotation pass
(`mirror_upkeep.py`): it stops any orphaned `mirror.sh` / `mirror.py` process (ppid 1) with its
whole tree — that is where an orphaned tailer `mongosh` lives — and any
orphaned forward carrying `ensure_prod_tunnel`'s exact signature (port
27100-27899 → 127.0.0.1:27017, its `-o` set). Each stop is logged as
`[mirror] sweep: stopping pid …`; nothing live, and no hand-made `ssh -L`, matches.

> **CI was repointed too, and no longer tunnels via Fly.**
> `.github/workflows/record-scrape-fixtures.yml` (through
> `scripts/ci/wait-for-mongo-tunnel.sh`) reaches prod Mongo over an ssh key
> pinned to a forced command on `mongo-1` — the narrowest route a driver-side
> read can use; `infra/nix/modules/roles/mongo-ci-read.nix` argues the case. That
> end needed a deploy key in GitHub secrets, which is why it landed separately
> from this local repoint; this one needs no new secret at all.

## Teardown

```
scripts/local-mirror/service.sh uninstall   # stop the sync agent
brew services stop mongodb-community@7.0     # stop the Mongo
```

Then stop exporting `MONGODB_MOVIES_MIRROR_URI` for the web app. To wipe the data,
`rm -rf "$(brew --prefix)/var/mongodb"` while it's stopped.

## Ports

| Port  | What                                                              |
|-------|-------------------------------------------------------------------|
| 27100-27899 | prod tunnel, one per caller (`ssh -N -L <port>:127.0.0.1:27017`) — everything except `/debug` reads, and the sync **source** |
| 28017 | native local Mongo — `/debug` mirror reads + the sync **target**, and the web dev server's `kinowo_local` |

Override the Mongo port with `LOCAL_MIRROR_PORT` (and match it in
`MONGODB_MOVIES_MIRROR_URI`).

## Indexes only the mirror carries

Production declares one `identity_traces` index (`family`). The rule, film and blocker indexes that hand investigations read
by (identity-investigation) are `mirror-indexes.js`'s: `seed.js` builds them on the filled collection, since a seed drops the
collection and its indexes with it; `mirror-indexes-spec.js` (rules-test.sh) and `mirror-sync-test.sh` hold it.
