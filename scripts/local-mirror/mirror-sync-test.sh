#!/usr/bin/env bash
# script-test: manual needs the local mirror replica set on 127.0.0.1:28017 (scripts/local-mirror/mirror.sh), where it creates and drops throwaway databases; no CI job has one
#
# Assertions for the parts of the sync that only a real replica set can show:
# where a tailer opens its stream, and whether the staleness gate can see a
# mirror holding documents prod deleted. Unlike the other specs here this one
# needs a server — change streams and the gate's own queries are the subject —
# so it runs against the local mirror Mongo (:28017) that mirror.sh already
# manages, in throwaway databases it drops afterwards. It never touches prod.
#
#   scripts/local-mirror/mirror-sync-test.sh
#
# Exits 0 when every case passes, 1 on the first failure, and 0 with a loud SKIP
# line when no local Mongo is running.
#
# Why this file exists: on 2026-08-29 a re-seed copied DE's `pending_movies`
# while three films were still incubating; the staging fold deleted those rows
# during the copy's remaining collections; the tailer opened AFTER the copy and
# never saw the deletes; and the staleness gate — which measures lag from
# `updatedAt` (a delete carries none) and drift from `movies` alone — called the
# result healthy. /debug showed three films stuck in staging that prod had
# folded an hour earlier. Both halves of that get a case here.

set -uo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/shell-spec.sh
. "$HERE/../shell-spec.sh" # wait_until

LOCAL_URI="mongodb://127.0.0.1:28017/?directConnection=true"
# Unique per run: two agents running this spec against the one :28017 server would otherwise share
# (and drop, on EXIT) each other's databases mid-case. `_pid<pid>` is the run-scoped marker
# (testkit's RunScopedDatabaseName): a killed run's pair is reclaimed by the next it run's sweep.
SRC_DB="kinowo_sync_spec_pid$$_${RANDOM}"
MIRROR_DB="${SRC_DB}_prod_mirror"
# Real mirrored collections, so mirror-targets.js's list covers them without the
# spec having to fake the target list. The incident happened in `pending_movies`
# (gone with the staging fold); `rating_cadence` stands in for it as a small
# mirrored collection no gate signal reads. `movies` is what the gate's other
# signals read, and has to look healthy so a case can only ever trip on the
# signal it is about.
GHOST_COLL="rating_cadence"

m() { mongosh "$LOCAL_URI" --quiet --eval "$1" 2>/dev/null; }
src() { m "db.getSiblingDB('$SRC_DB').getCollection('$1')${2}"; }
mir() { m "db.getSiblingDB('$MIRROR_DB').getCollection('$1')${2}"; }

# Runs one of the sync's own mongosh entry points exactly as mirror.sh does,
# with the local server standing in for both prod and the mirror.
run_script() {
  mongosh "$LOCAL_URI" --quiet --eval "var DST='$LOCAL_URI'; var SRC_DB='$SRC_DB'; var FENCE_DIR='${FENCE_DIR:-}'" \
    "${@/#/--file=}" >/dev/null 2>&1
}

if ! grep -q 1 <<<"$(m 'db.adminCommand({ping:1}).ok')"; then
  echo "[spec] mirror sync: SKIPPED — no Mongo on 127.0.0.1:28017"
  echo "       start one with scripts/local-mirror/start-local-mongo.sh to run these cases"
  exit 0
fi

reset_dbs() {
  m "db.getSiblingDB('$SRC_DB').dropDatabase(); db.getSiblingDB('$MIRROR_DB').dropDatabase()" >/dev/null
}
trap reset_dbs EXIT

failures=0
pass() { echo "  ok   $1"; }
fail() { echo "  FAIL $1"; failures=$((failures + 1)); }

echo "[spec] mirror sync"

# ── A write during the seed → tail gap still reaches the mirror ──────────────
# seed.js used to clear the resume token on its way out, so tail.js opened "from
# now" — from the moment the LAST collection finished copying. Anything written
# to an earlier collection in between was lost with nothing to repair it.
seed_tail_gap() {
  local what="a delete during the seed→tail gap still reaches the mirror"
  reset_dbs
  src "$GHOST_COLL" ".insertMany([{_id:'keep'},{_id:'doomed'}])" >/dev/null

  run_script "$HERE/mirror-targets.js" "$HERE/mirror-indexes.js" "$HERE/seed.js"
  if [ "$(mir "$GHOST_COLL" '.countDocuments({})' | tr -d '[:space:]')" != "2" ]; then
    fail "$what (the seed did not copy both rows)"; return
  fi

  # The race: a write landing between the copy and the tailer's first read.
  src "$GHOST_COLL" ".deleteOne({_id:'doomed'})" >/dev/null

  run_script "$HERE/mirror-targets.js" "$HERE/stream-start.js" "$HERE/fence-rule.js" "$HERE/tail.js" &
  local tailpid=$!
  # The tailer blocks on an idle stream by design, so it is stopped on the clock
  # rather than trusted to end. Generous enough that a slow apply cannot be read
  # as a lost event — a false PASS is the only outcome worse than a false FAIL.
  sleep 5
  kill "$tailpid" 2>/dev/null; wait "$tailpid" 2>/dev/null

  local ghost kept
  ghost="$(mir "$GHOST_COLL" ".countDocuments({_id:'doomed'})" | tr -d '[:space:]')"
  kept="$(mir  "$GHOST_COLL" ".countDocuments({_id:'keep'})"   | tr -d '[:space:]')"
  if [ "$kept" != "1" ];  then fail "$what (the tailer lost a row the seed had copied)"; return; fi
  if [ "$ghost" != "0" ]; then fail "$what (tail.js started past the delete)";           return; fi
  pass "$what"
}

# ── A seed builds the indexes only the mirror carries ────────────────────────
# Production declares one `identity_traces` index (family); the rule, film and blocker ones investigations read by hand are
# built by the seed (mirror-indexes.js), which dropped them with the collection.
a_seed_builds_the_mirror_only_indexes() {
  local what="a seed builds identity_traces' rules, film and sparse blocker indexes beside prod's family one"
  reset_dbs
  src "identity_traces" ".insertOne({_id:'t', rules:['r'], film:1, family:'f'})" >/dev/null
  run_script "$HERE/mirror-targets.js" "$HERE/mirror-indexes.js" "$HERE/seed.js"
  local got
  got="$(mir identity_traces ".getIndexes().filter(i => i.name != '_id_').map(i => i.name + (i.sparse ? ':sparse' : '')).sort().join(',')" | tr -d '[:space:]')"
  if [ "$got" = "blocker_1:sparse,film_1,rules_1" ]; then pass "$what"
  else fail "$what (got ${got:-nothing})"; fi
}

# ── The gate sees a mirror holding documents prod deleted ────────────────────
# Everything else here is deliberately healthy — same `movies` on both sides, no
# missing collection, no torn-seed mark — so these cases can only trip on the
# count comparison the ghost rule added. staleness.js exits 3 for stale.
staleness_verdict() {
  local code
  # No `set +e`/`set -e` pair here: the spec runs without errexit, and a `set -e` left behind made every later
  # `kill; wait` of a tailer (wait returns 143) exit the whole spec, so this case could only run last.
  mongosh "$LOCAL_URI" --quiet --eval "var DST='$LOCAL_URI'; var SRC_DB='$SRC_DB'" \
    --file "$HERE/mirror-targets.js" --file "$HERE/staleness-rule.js" --file "$HERE/staleness.js" \
    >/dev/null 2>&1
  code=$?
  echo "$code"
}

healthy_pair() {
  reset_dbs
  src movies ".insertOne({_id:'a-film'})" >/dev/null
  mir movies ".insertOne({_id:'a-film'})" >/dev/null
}

# An excess seen for the FIRST time is not yet evidence: it is what a mirror
# still catching up looks like, and what two counts taken a round-trip apart
# look like while the read-model projector rewrites a collection. Measured on
# prod — UK showed a `movies` and `screenings` excess with lag reading 0ms that
# was gone on the next run. A re-seed for one of those costs a full copy.
tolerates_a_first_sighting() {
  local what="an excess seen for the first time does not re-seed"
  healthy_pair
  mir "$GHOST_COLL" ".insertOne({_id:'maybe-catching-up'})" >/dev/null
  if [ "$(staleness_verdict)" = "0" ]; then pass "$what"
  else fail "$what (one sample re-seeded — this is the thrash guard)"; fi
}

# …but one that has STOOD is a delete the mirror is never going to receive. The
# watch's own note is what carries that across runs, so back-dating it is the
# same state a mirror reaches by sitting ahead for a quarter of an hour.
detects_a_standing_ghost() {
  local what="a row the mirror has held for longer than catch-up reads as stale"
  healthy_pair
  mir "$GHOST_COLL" ".insertOne({_id:'ghost'})" >/dev/null
  staleness_verdict >/dev/null                   # first sighting, recorded
  m "db.getSiblingDB('$MIRROR_DB').getCollection('__mirror_state').updateOne(
       {_id:'$SRC_DB:ahead'},
       {\$set:{'collections.$GHOST_COLL.since': Date.now() - 20*60*1000}})" >/dev/null
  if [ "$(staleness_verdict)" = "3" ]; then pass "$what"
  else fail "$what (the gate called a mirror with a standing ghost row fresh)"; fi
}

leaves_a_clean_mirror_alone() {
  local what="the same mirror without the ghost row reads as fresh"
  healthy_pair
  if [ "$(staleness_verdict)" = "0" ]; then pass "$what"
  else fail "$what (the gate would re-seed a healthy mirror)"; fi
}

# An excess that resolves must leave NO trace, or the next one inherits its age
# and re-seeds immediately.
forgets_an_excess_that_clears() {
  local what="an excess that clears is forgotten, not carried forward"
  healthy_pair
  mir "$GHOST_COLL" ".insertOne({_id:'transient'})" >/dev/null
  staleness_verdict >/dev/null                   # first sighting, recorded
  mir "$GHOST_COLL" ".deleteOne({_id:'transient'})" >/dev/null
  staleness_verdict >/dev/null                   # back in line — the note must drop it
  local remembered
  remembered="$(m "db.getSiblingDB('$MIRROR_DB').getCollection('__mirror_state')
                     .countDocuments({_id:'$SRC_DB:ahead', 'collections.$GHOST_COLL': {\$exists: true}})" | tr -d '[:space:]')"
  if [ "$remembered" = "0" ]; then pass "$what"
  else fail "$what (a resolved excess stayed on the watch list)"; fi
}

# A seed cannot leave documents prod deleted behind, so it must clear the watch
# too — a note left over is already old enough to re-seed on the next audit,
# which is a copy that triggers the next copy.
a_seed_clears_the_watch() {
  local what="a fresh seed clears the ahead-watch it inherited"
  healthy_pair
  mir "$GHOST_COLL" ".insertOne({_id:'ghost'})" >/dev/null
  staleness_verdict >/dev/null                   # records the sighting
  run_script "$HERE/mirror-targets.js" "$HERE/mirror-indexes.js" "$HERE/seed.js"
  local remembered
  remembered="$(m "db.getSiblingDB('$MIRROR_DB').getCollection('__mirror_state')
                     .countDocuments({_id:'$SRC_DB:ahead'})" | tr -d '[:space:]')"
  if [ "$remembered" = "0" ]; then pass "$what"
  else fail "$what (the seed left a watch entry that will re-seed again)"; fi
}

# ── Both copy paths keep every number's exact BSON type ──────────────────────
# mongosh decodes a BSON double to a plain JS number, and writes a whole-number
# JS number back as Int32 — so a seed or a tail that round-trips a document
# through JS turns prod's `confidence: 1.0` (double) into `1` (int). The prod
# codecs other mirror readers use (web's movieRepo, /debug) then refuse it:
# "Value expected to be of type DOUBLE is of unexpected type INT32". Each field
# below is one type the mirror must not change, nested ones included.
NUMBERS_DOC="{d: Double(1.0), i: Int32(7), l: Long(5), dec: Decimal128('1.5'), nested: [{c: Double(2.0)}]}"
EXPECTED_TYPES='double,int,long,decimal,double'

mirrored_types() {
  mir "$GHOST_COLL" ".aggregate([{\$match:{_id:'$1'}},{\$project:{_id:0,t:[
    {\$type:'\$d'},{\$type:'\$i'},{\$type:'\$l'},{\$type:'\$dec'},{\$type:{\$arrayElemAt:['\$nested.c',0]}}]}}])
    .toArray().map(r => r.t.join(',')).join('')" | tr -d '[:space:]'
}

keeps_number_types() {
  local what_seed="a seed keeps every number's BSON type"
  local what_tail="a tailed insert and update keep every number's BSON type"
  reset_dbs
  src "$GHOST_COLL" ".insertOne(Object.assign({_id:'seeded'}, $NUMBERS_DOC))" >/dev/null
  run_script "$HERE/mirror-targets.js" "$HERE/mirror-indexes.js" "$HERE/seed.js"
  local got
  got="$(mirrored_types seeded)"
  if [ "$got" = "$EXPECTED_TYPES" ]; then pass "$what_seed"
  else fail "$what_seed (expected $EXPECTED_TYPES, got ${got:-nothing})"; fi

  src "$GHOST_COLL" ".insertOne(Object.assign({_id:'inserted'}, $NUMBERS_DOC))" >/dev/null
  src "$GHOST_COLL" ".insertOne({_id:'updated'})" >/dev/null
  src "$GHOST_COLL" ".updateOne({_id:'updated'}, {\$set: $NUMBERS_DOC})" >/dev/null
  run_script "$HERE/mirror-targets.js" "$HERE/stream-start.js" "$HERE/fence-rule.js" "$HERE/tail.js" &
  local tailpid=$!
  sleep 5
  kill "$tailpid" 2>/dev/null; wait "$tailpid" 2>/dev/null
  local inserted updated
  inserted="$(mirrored_types inserted)"
  updated="$(mirrored_types updated)"
  if [ "$inserted" = "$EXPECTED_TYPES" ] && [ "$updated" = "$EXPECTED_TYPES" ]; then pass "$what_tail"
  else fail "$what_tail (expected $EXPECTED_TYPES, got insert ${inserted:-nothing} / update ${updated:-nothing})"; fi
}

# ── A what-if's fence holds the tailer ───────────────────────────────────────
# identity-what-if resolves its base and its head minutes apart over the mirror's current listings; a change tailed
# between them had each side read another corpus (2026-11-20, lane A3). While its fence is in force (fence-rule.js)
# tail.js holds every change unapplied, and applies it once the fence lifts.
a_fence_holds_the_tail() {
  local what_held="a change tailed while a what-if's fence is in force is held, unapplied"
  local what_lifted="...and applied once the fence lifts"
  reset_dbs
  src "$GHOST_COLL" ".insertOne({_id:'before'})" >/dev/null
  run_script "$HERE/mirror-targets.js" "$HERE/mirror-indexes.js" "$HERE/seed.js"
  local fences log; fences="$(mktemp -d)"; log="$fences/tail.log"
  mkdir -p "$fences/$SRC_DB"
  echo "$(( $(date +%s) + 600 )) run" > "$fences/$SRC_DB/what-if-1"
  # the tailer's own output, unlike run_script's: its "holding" line is the moment the change is in hand and held
  mongosh "$LOCAL_URI" --quiet --eval "var DST='$LOCAL_URI'; var SRC_DB='$SRC_DB'; var FENCE_DIR='$fences'" \
    --file "$HERE/mirror-targets.js" --file "$HERE/stream-start.js" --file "$HERE/fence-rule.js" --file "$HERE/tail.js" \
    > "$log" 2>&1 &
  local tailpid=$!
  wait_until "the tailer watches" grep -q 'watching' "$log"
  src "$GHOST_COLL" ".insertOne({_id:'during'})" >/dev/null
  if wait_until "the tailer holds the change for the fence" grep -q 'holding changes for the what-if fence what-if-1' "$log" &&
     [ "$(mir "$GHOST_COLL" ".countDocuments({_id:'during'})" | tr -d '[:space:]')" = "0" ]; then pass "$what_held"
  else fail "$what_held (the tailer applied it through the fence: $(cat "$log"))"; fi
  rm -f "$fences/$SRC_DB/what-if-1"
  if wait_until "the held change reaches the mirror" \
       "[ \"\$(mir $GHOST_COLL \".countDocuments({_id:'during'})\" | tr -d '[:space:]')\" = 1 ]"; then pass "$what_lifted"
  else fail "$what_lifted (the change never reached the mirror)"; fi
  kill "$tailpid" 2>/dev/null; wait "$tailpid" 2>/dev/null
  rm -rf "$fences"
}

# The README's one-off "re-seed every mirror" lever plants the torn-seed mark
# rather than stopping the service: the running daemon's own audit then re-seeds
# each database on its next pass. That only works while the gate reads the mark.
a_planted_seed_mark_re_seeds() {
  local what="a planted torn-seed mark makes an otherwise healthy mirror re-seed"
  healthy_pair
  m "db.getSiblingDB('$MIRROR_DB').getCollection('__mirror_state').updateOne(
       {_id:'$SRC_DB:seed'}, {\$set:{incomplete:true}}, {upsert:true})" >/dev/null
  if [ "$(staleness_verdict)" = "3" ]; then pass "$what"
  else fail "$what (the gate ignored the mark — the README's re-seed lever is dead)"; fi
}

# An unfiltered countDocuments() is an aggregate that scans the whole collection; run against prod
# every cycle it examined ~1.3e9 documents in a week. The gate counts from collection metadata.
counts_without_scanning_the_source() {
  local what="the staleness gate counts the source from metadata, never a scanning aggregate"
  healthy_pair
  m "db.getSiblingDB('$SRC_DB').setProfilingLevel(2)" >/dev/null
  staleness_verdict >/dev/null
  local scans
  scans="$(m "const d=db.getSiblingDB('$SRC_DB'); d.setProfilingLevel(0);
    const n=d.system.profile.countDocuments({'command.aggregate':{\$exists:true}, 'command.pipeline.\$group':{\$exists:true}});
    d.system.profile.drop(); n" | tr -d '[:space:]')"
  if [ "$scans" = "0" ]; then pass "$what"
  else fail "$what ($scans scanning count aggregate(s) hit the source)"; fi
}

seed_tail_gap
a_seed_builds_the_mirror_only_indexes
keeps_number_types
a_fence_holds_the_tail
a_planted_seed_mark_re_seeds
counts_without_scanning_the_source
leaves_a_clean_mirror_alone
tolerates_a_first_sighting
detects_a_standing_ghost
forgets_an_excess_that_clears
a_seed_clears_the_watch

if [ "$failures" -gt 0 ]; then echo "[spec] mirror sync: $failures failure(s)"; exit 1; fi
echo "[spec] mirror sync: all cases pass"
