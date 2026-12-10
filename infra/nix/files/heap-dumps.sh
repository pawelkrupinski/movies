#!/usr/bin/env bash
# Keep the JVM heap dumps of every kinowo pod bounded, oldest deleted first.
#
#   heap-dumps.sh dump-file <dir>     # prints the -XX:HeapDumpPath FILE this JVM start should use
#   heap-dumps.sh prune <dir>         # one app-country directory: count + size budget (1 dump if
#                                     # <dir> is not its own mount, i.e. not yet the hostPath)
#   heap-dumps.sh prune-all <root>    # every <root>/<app>-<country>/, then a total budget over all
#   heap-dumps.sh compress <root>     # gzip every settled .hprof under <root> (one level of subdirs)
#   heap-dumps.sh report <root>       # Prometheus text: files/bytes/newest per directory
#
# ONE FILE, TWO CALLERS. The image copies it to bin/heap-dumps.sh (build.sbt) and the container
# CMD runs `dump-file` + `prune` against its OWN directory before the JVM starts. The node runs
# `compress` + `prune-all` + `report` from a systemd timer (modules/fleet/heap-dumps.nix) over the
# whole hostPath, so the budget holds even for a pod that never restarts. It lives under infra/
# because the flake root is infra/ and nix cannot read a file outside it; the image can read
# anything in the repo.
#
# WHERE THE DUMPS LIVE: /var/lib/kinowo/heapdumps/<app>-<country>/ on k3s-worker-1, a hostPath
# every web and worker pod mounts at /data/heapdumps through a per-app-country subPath. It
# outlives the pod, which the web tier's emptyDir did not: web-pl heap-OOMed on 2026-09-23 and
# the dump went with the pod. See docs/heap-dumps.md.
#
# ------------------------------------------------------------------------------------------------
# THE BUDGET, and why these numbers
# ------------------------------------------------------------------------------------------------
#
# A dump is roughly the LIVE heap, so it is at most -Xmx: 384m for most web pods, 1024m web-us,
# 1280m worker-us, whose one real dump measured 1.39 GB. The node's root disk is 150G with ~129G
# free (2026-09-24), shared with the container image store (~13G after its daily collection).
#
#   HEAPDUMP_KEEP=3                   per app-country. The newest explains the latest death; two
#                                     more say whether it is the same death. Beyond that it is a
#                                     crash loop, and the first three of a loop are the evidence.
#   HEAPDUMP_MAX_BYTES=4 GiB          per app-country: three worst-case worker-us dumps fit.
#   HEAPDUMP_TOTAL_MAX_BYTES=16 GiB   over all ten app-countries. ~11% of the disk: with images and
#                                     the OS the root stays near 30%, far below the "under 40%
#                                     free" clause of FilesystemWillFillWithin7Days, so forensics
#                                     can never be what pages about the disk.
#
# Defaults live HERE rather than in a ConfigMap on purpose -- the Dockerfile's note on the old
# HEAPDUMP_KEEP says why: a ConfigMap value on this fleet reaches the cluster only by hand. The
# environment overrides exist for the tests.
#
# ------------------------------------------------------------------------------------------------
# A DUMP BEING WRITTEN IS NEVER DELETED
# ------------------------------------------------------------------------------------------------
#
# The JVM writes straight to its final name, so an in-progress dump looks like any other .hprof.
# Anything modified within HEAPDUMP_SETTLE_MINUTES (10) is left alone by every command here: it
# still COUNTS toward the budget, so older files go first, but it is never itself removed,
# renamed or compressed. A 1.4 GB dump takes well under a minute to write. `compress` writes to
# `<name>.gz.tmp` and renames, so a half-written .gz is never counted as a dump; a stale .tmp (a
# killed compression) is cleaned up once it has settled.
set -euo pipefail

KEEP="${HEAPDUMP_KEEP:-3}"
MAX_BYTES="${HEAPDUMP_MAX_BYTES:-$((4 * 1024 * 1024 * 1024))}"
TOTAL_MAX_BYTES="${HEAPDUMP_TOTAL_MAX_BYTES:-$((16 * 1024 * 1024 * 1024))}"
SETTLE_SECONDS=$(( ${HEAPDUMP_SETTLE_MINUTES:-10} * 60 ))

# Stamped as the JVM's logback lines are (`HH:MM:SS LEVEL  text`), so the log shipper reads
# `level=INFO` off it (infra/nix/modules/fleet/logs.nix) instead of filing a level-less row: the
# pod-start status line was ~40 such rows a day that read as unlevelled noise.
log() { echo "$(date -u +%H:%M:%S) INFO  heap-dumps: $*"; }

# GNU first (the image and the node), BSD second (a developer's macOS running the tests).
mtime_of() { stat -c %Y "$1" 2>/dev/null || stat -f %m "$1"; }
size_of()  { stat -c %s "$1" 2>/dev/null || stat -f %z "$1"; }
utc_stamp() { date -u -d "@$1" +%Y%m%dT%H%M%SZ 2>/dev/null || date -u -r "$1" +%Y%m%dT%H%M%SZ; }

now=$(date +%s)
settled() { [ $(( now - $(mtime_of "$1") )) -ge "$SETTLE_SECONDS" ]; }

# "<mtime> <bytes> <path>" per dump in the given directories, OLDEST FIRST. A dump is a .hprof
# or a compressed .hprof.gz; .tmp files are never dumps.
list_dumps() {
  local d f
  for d in "$@"; do
    [ -d "$d" ] || continue
    for f in "$d"/*.hprof "$d"/*.hprof.gz; do
      [ -f "$f" ] || continue
      echo "$(mtime_of "$f") $(size_of "$f") $f"
    done
  done | sort -n -k1,1 -k3,3
}

# Delete oldest-first until at most <keep> files and <max> bytes remain. Unsettled files count
# but are skipped.
enforce() {
  local keep="$1" max="$2" scope="$3"; shift 3
  local listing count=0 total=0 m s p
  listing="$(list_dumps "$@")"
  [ -n "$listing" ] || return 0
  while read -r m s p; do count=$((count + 1)); total=$((total + s)); done <<< "$listing"
  while read -r m s p; do
    if [ "$count" -le "$keep" ] && [ "$total" -le "$max" ]; then break; fi
    if [ $(( now - m )) -lt "$SETTLE_SECONDS" ]; then
      log "kept $p ($s bytes): written within the last $((SETTLE_SECONDS / 60)) min, may still be in progress"
      continue
    fi
    rm -f -- "$p"
    count=$((count - 1)); total=$((total - s))
    log "deleted $p ($s bytes) to bring $scope under $keep files / $max bytes"
  done <<< "$listing"
}

# Stale temporaries from a compression that was killed part way.
drop_stale_tmp() {
  local f
  for f in "$1"/*.tmp; do
    [ -f "$f" ] || continue
    if settled "$f"; then rm -f -- "$f"; log "deleted stale temporary $f"; fi
  done
}

# The fixed name a JVM picks when -XX:HeapDumpPath is a directory (java_pid1.hprof, since the JVM
# is pid 1 in a container). It refuses to overwrite it, so every OOM after the first would write
# nothing. Only an image older than dump-file produces it; rename it to its own write time.
rotate_fixed_names() {
  local f
  for f in "$1"/java_pid*.hprof; do
    [ -f "$f" ] || continue
    settled "$f" || continue
    mv -- "$f" "$1/oom-$(utc_stamp "$(mtime_of "$f")")-${f##*/java_}"
  done
}

# tally <dir>: "<files> <bytes> <newest>" of its dumps -- the newest being the write time of the newest DEATH (see
# report), 0 for none. THE NEWEST DEATH, NOT THE NEWEST FILE: HeapDumpWritten reads this gauge, so only the names a
# dying JVM writes count -- this start's -XX:HeapDumpPath (`dump-file`: <dir>_<pod>_<start>), the
# liveness watchdog's wedge-<millis>, and a java_pid1 the prune renamed oom-*. Every other dump
# (POST /heapdump's requested-*, or one taken by hand from the node under any name) is kept and
# counted like any other, but is not a JVM dying. An allowlist because a denylist cannot know
# what a person will call a dump: requested-* paged on 2026-09-29, and two hand-named ones
# (uk-gc-creep-1007, uk-after-1007) paged as worker-uk deaths on 2026-10-07.
tally() {
  local files=0 bytes=0 newest=0 m s p
  while read -r m s p; do
    files=$((files + 1)); bytes=$((bytes + s))
    case "${p##*/}" in "${1##*/}"_*|wedge-*|oom-*) [ "$m" -le "$newest" ] || newest=$m ;; esac
  done < <(list_dumps "$1")
  echo "$files $bytes $newest"
}

summary() {
  local files bytes
  read -r files bytes _ <<< "$(tally "$1")"
  log "dir=$1 files=$files bytes=$bytes keep=$KEEP max_bytes=$MAX_BYTES"
}

# IS <dir> A MOUNT OF ITS OWN (the node's hostPath), or just a directory inside /data?
#
# The image and the GitOps manifests deploy separately, so this image can boot with the OLD
# manifests, where /data/heapdumps is a plain directory on the pod's sized emptyDir (web) or its
# PVC (worker). There an emptyDir over its sizeLimit gets the POD EVICTED, and the budget below
# (3 dumps / 4 GiB) could put it over. So off the hostPath the prune keeps ONE dump -- the rule
# the image had before, and the one NodeMemoryBudgetSpec sizes that volume for (the kept dump
# plus the one being written <= 2 x -Xmx <= sizeLimit). The volume's sizeLimit is not visible
# from inside the container (df there reads the node's disk), so the count is the bound.
#
# /proc/self/mountinfo, field 5, is every mount point; a hostPath (subPath or not) is one, a
# directory on the emptyDir is not. An unreadable mountinfo means "not the hostPath": the safe side.
is_mount_point() {
  local mountinfo="${HEAPDUMP_MOUNTINFO:-/proc/self/mountinfo}" target
  target="$(cd "$1" && pwd -P)"
  [ -r "$mountinfo" ] || return 1
  awk -v t="$target" '$5 == t { found = 1 } END { exit !found }' "$mountinfo"
}

# ------------------------------------------------------------------------------------------------
# THE COMMANDS, one function each (a small decision and a loop at most); the dispatch at the end
# ------------------------------------------------------------------------------------------------

cmd_dump_file() {
  local dir="${1:?usage: heap-dumps.sh dump-file <dir>}"
  # POD, COUNTRY AND START TIME, so no two JVM starts can ever name the same file. The worker
  # names its country KINOWO_COUNTRIES, the web KINOWO_COUNTRY.
  echo "$dir/${BIN:-app}-${KINOWO_COUNTRY:-${KINOWO_COUNTRIES:-unknown}}_${HOSTNAME:-$(hostname)}_$(utc_stamp "$now").hprof"
}

cmd_prune() {
  local dir="${1:?usage: heap-dumps.sh prune <dir>}"
  if [ ! -d "$dir" ]; then log "dir=$dir absent, nothing to prune"; return 0; fi
  rotate_fixed_names "$dir"
  drop_stale_tmp "$dir"
  if ! is_mount_point "$dir"; then
    KEEP=1
    log "dir=$dir is not the node's heap-dump hostPath (older manifests): keeping 1 dump so the pod's own volume cannot overflow"
  fi
  enforce "$KEEP" "$MAX_BYTES" "$dir" "$dir"
  summary "$dir"
}

# The directories directly under <root>, one per line (no trailing slash).
dump_directories() {
  local d
  for d in "$1"/*/; do if [ -d "$d" ]; then echo "${d%/}"; fi; done
}

cmd_prune_all() {
  local root="${1:?usage: heap-dumps.sh prune-all <root>}" d
  local dirs=()
  if [ ! -d "$root" ]; then log "root=$root absent, nothing to prune"; return 0; fi
  while IFS= read -r d; do dirs+=("$d"); done < <(dump_directories "$root")
  [ "${#dirs[@]}" -gt 0 ] || { log "root=$root holds no dump directories"; return 0; }
  for d in "${dirs[@]}"; do
    rotate_fixed_names "$d"
    drop_stale_tmp "$d"
    enforce "$KEEP" "$MAX_BYTES" "$d" "$d"
  done
  # THE TOTAL LAST, across directories: a country that crash-loops must not keep another
  # country's older evidence alive past the node's budget, and must not be spared its own.
  enforce 2147483647 "$TOTAL_MAX_BYTES" "$root" "${dirs[@]}"
  for d in "${dirs[@]}"; do summary "$d"; done
}

cmd_compress() {
  local root="${1:?usage: heap-dumps.sh compress <root>}" f
  [ -d "$root" ] || return 0
  # hprof is mostly zeroed padding and repeated ids: gzip -1 takes a 1.4 GB dump to roughly a
  # quarter in ~15s of one core, which is why it runs on the node's timer and never on a boot.
  for f in "$root"/*.hprof "$root"/*/*.hprof; do
    [ -f "$f" ] || continue
    settled "$f" || continue
    gzip -1 -c -- "$f" > "$f.gz.tmp"
    touch -r "$f" "$f.gz.tmp"
    mv -- "$f.gz.tmp" "$f.gz"
    rm -f -- "$f"
    log "compressed $f -> $f.gz ($(size_of "$f.gz") bytes)"
  done
}

# report_directory <dir>: the three gauges of one app-country directory.
report_directory() {
  local name="${1##*/}" files bytes newest
  read -r files bytes newest <<< "$(tally "$1")"
  echo "kinowo_heapdumps_files{dir=\"$name\"} $files"
  echo "kinowo_heapdumps_bytes{dir=\"$name\"} $bytes"
  echo "kinowo_heapdumps_newest_timestamp_seconds{dir=\"$name\"} $newest"
}

cmd_report() {
  local root="${1:?usage: heap-dumps.sh report <root>}" d
  printf '# HELP kinowo_heapdumps_files %s\n# TYPE kinowo_heapdumps_files gauge\n' "Heap dumps kept on the node, per app-country directory."
  printf '# HELP kinowo_heapdumps_bytes %s\n# TYPE kinowo_heapdumps_bytes gauge\n' "Bytes of heap dumps kept on the node, per app-country directory."
  printf '# HELP kinowo_heapdumps_newest_timestamp_seconds %s\n# TYPE kinowo_heapdumps_newest_timestamp_seconds gauge\n' "Write time of the newest heap dump a JVM wrote as it died (OOM or wedged watchdog) per directory; requested and hand-taken dumps are excluded (0 = none)."
  if [ -d "$root" ]; then
    while IFS= read -r d; do report_directory "$d"; done < <(dump_directories "$root")
  fi
  printf '# HELP kinowo_heapdumps_budget_bytes %s\n# TYPE kinowo_heapdumps_budget_bytes gauge\n' "The total the node-side prune holds all heap dumps under."
  echo "kinowo_heapdumps_budget_bytes $TOTAL_MAX_BYTES"
}

cmd="${1:-}"; shift || true
case "$cmd" in
  dump-file) cmd_dump_file "$@" ;;
  prune) cmd_prune "$@" ;;
  prune-all) cmd_prune_all "$@" ;;
  compress) cmd_compress "$@" ;;
  report) cmd_report "$@" ;;
  *)
    echo "usage: heap-dumps.sh {dump-file|prune|prune-all|compress|report} <dir>" >&2
    exit 2
    ;;
esac
