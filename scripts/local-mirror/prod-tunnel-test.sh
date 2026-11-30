#!/usr/bin/env bash
# prod-tunnel.sh gives every caller a forward of its own on a free local port, so one script closing its tunnel never
# cuts another's. ssh, nc and mongosh are stubs: no network, no prod, no real forward.
# The forward is the frozen shell's (KINOWO_PROD_TUNNEL_LEGACY=1); the Python one is held by scripts/lib/mongo/prod_tunnel_test.py.
# Run: bash scripts/local-mirror/prod-tunnel-test.sh
set -uo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../.." && pwd)"
. "$REPO_ROOT/scripts/shell-spec.sh"

scratch="$(mktemp -d)"; trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch/bin"
# nc: a port "accepts" while the ssh that opened it lives ($scratch/open/<port> holds its pid); ssh records its -L spec,
# and opens that port until it is killed, as a real forward does
mkdir -p "$scratch/open"
cat > "$scratch/bin/nc" <<STUB
#!/bin/sh
for a; do port=\$a; done
[ -e "$scratch/open/\$port" ] && kill -0 "\$(cat "$scratch/open/\$port")" 2>/dev/null
STUB
cat > "$scratch/bin/ssh" <<STUB
#!/bin/sh
echo "\$*" >> "$scratch/ssh-args"
while [ "\$1" != -L ]; do shift; done
echo "\$2" >> "$scratch/ssh-forwards"
echo \$\$ > "$scratch/open/\${2%%:*}"
exec sleep 30
STUB
printf '#!/bin/sh\nexit 0\n' > "$scratch/bin/mongosh"
chmod +x "$scratch/bin"/*
export PATH="$scratch/bin:$PATH"
unset PROD_TUNNEL_PORT KINOWO_MONGO_SSH
export KINOWO_PROD_TUNNEL_LEGACY=1

in_tunnel() { bash -c '. "'"$HERE"'/prod-tunnel.sh"; '"$1"; }

# one shell throughout: the pid-derived start is per process
# shellcheck disable=SC2016
out="$(in_tunnel '
  p=$(prod_tunnel_free_port); echo "free=$p"
  echo "pinned=$(PROD_TUNNEL_PORT=27555 prod_tunnel_free_port)"
  python3 -c "import socket, sys, time; s = socket.socket(); s.bind((\"127.0.0.1\", int(sys.argv[1]))); s.listen(128); print(\"up\", flush=True); time.sleep(20)" "$p" > "'"$scratch"'/listener" &
  listener=$!
  . "'"$REPO_ROOT"'/scripts/shell-spec.sh"; wait_until "the listener is bound" grep -q up "'"$scratch"'/listener"
  echo "skipped=$(prod_tunnel_free_port) taken=$p"; kill "$listener" 2>/dev/null
  echo "uri=$(prod_tunnel_uri mongodb://u:p@10.20.0.13:27017/kinowo)"')"
val() { printf '%s\n' "$out" | sed -n "s/.*$1=\([^ ]*\).*/\1/p" | head -1; }
port="$(val free)"
check "the default port is a free one in 27100-27899, not 27017" "yes" "$([ "$port" -ge 27100 ] && [ "$port" -lt 27900 ] && echo yes || echo no)"
check "a pinned PROD_TUNNEL_PORT wins" "27555" "$(val pinned)"
# Neither the next port nor a backlog of one: under a parallel run another copy may hold port+1, and its probes, queued
# unaccepted on a listen(1) listener, made this one's probe reset and read the held port as free (2026-11-30).
skipped="$(val skipped)"
check "a port something already accepts on is skipped" "yes" \
  "$([ "$skipped" != "$port" ] && [ "$skipped" -ge 27100 ] && [ "$skipped" -lt 27900 ] && echo yes || echo "no ($skipped)")"
check "the URI names the same port the tunnel will take" "mongodb://u:p@127.0.0.1:$port/kinowo?directConnection=true" "$(val uri)"

# Two callers at once: B opens its own forward while A's is up, and A closing cuts nothing of B's.
two_callers() {
  bash -c '
    . "'"$HERE"'/prod-tunnel.sh"
    uri_a="$(prod_tunnel_uri mongodb://u:p@10.20.0.13:27017/kinowo)"; init_prod_tunnel a "$uri_a"; ensure_prod_tunnel >/dev/null || exit 1
    port_a=$PROD_TUNNEL_PORT; pid_a=$PROD_TUNNEL_PID
    (
      . "'"$HERE"'/prod-tunnel.sh"
      PROD_TUNNEL_PORT=$((port_a + 1))
      uri_b="$(prod_tunnel_uri mongodb://u:p@10.20.0.13:27017/kinowo)"; init_prod_tunnel b "$uri_b"; ensure_prod_tunnel >/dev/null || exit 1
      echo "b=$PROD_TUNNEL_PORT pid_b=$PROD_TUNNEL_PID" > "'"$scratch"'/b"
      sleep 1; kill -0 $PROD_TUNNEL_PID && echo alive >> "'"$scratch"'/b"
      close_prod_tunnel
    ) &
    wait $!
    echo "a=$port_a" > "'"$scratch"'/a"
    kill -0 "$pid_a" && echo a-alive >> "'"$scratch"'/a"
    close_prod_tunnel
  '
}
two_callers
check "each caller's ssh forwards its own port to prod's 27017" "2" "$(grep -c ':127.0.0.1:27017$' "$scratch/ssh-forwards")"
check "the two callers use different ports" "2" "$(cut -d: -f1 "$scratch/ssh-forwards" | sort -u | wc -l | tr -d ' ')"
check "one caller closing its tunnel leaves the other's up" "a-alive" "$(grep a-alive "$scratch/a")"
# The forward must be THIS ssh's own connection, whatever ~/.ssh/config says. Under `ControlMaster auto` +
# `ControlPersist` (the laptop's `Host *` since 2026-11-02) ssh hands the forward to a backgrounded master (ppid 1, the
# same argv): close_prod_tunnel then kills only the client, the master keeps the port for an hour, and mirror.sh's
# orphan sweep, seeing a ppid-1 forward, kills the LIVE tunnel. The mirror restarted every ~50 s, 2026-11-06 → 11-09.
check "every tunnel ssh opts out of connection sharing" "2 2" \
  "$(grep -c -- '-o ControlMaster=no' "$scratch/ssh-args") $(grep -c -- '-o ControlPath=none' "$scratch/ssh-args")"
check "ensure_prod_tunnel exports the port it took" "yes" "$(bash -c '. "'"$HERE"'/prod-tunnel.sh"; ensure_prod_tunnel >/dev/null; bash -c "[ -n \"\$PROD_TUNNEL_PORT\" ]" && echo yes; close_prod_tunnel')"
# An ssh that exits at once (refused login, unreachable host) is reported as an ssh exit with its code, at once —
# not as "did not answer within 30s", which sent the reader looking for a slow prod (2026-11-04).
mkdir -p "$scratch/refusing"
printf '#!/bin/sh\nexit 255\n' > "$scratch/refusing/ssh"; chmod +x "$scratch/refusing/ssh"
refused="$(PATH="$scratch/refusing:$PATH" bash -c '. "'"$HERE"'/prod-tunnel.sh"; s=$SECONDS; ensure_prod_tunnel; echo "rc=$? took=$((SECONDS - s))"' 2>&1)"
check "an ssh that exits at once is reported with its exit code" "1" "$(printf '%s\n' "$refused" | grep -c 'exited (code 255) before prod answered')"
check "...and fails without waiting out the 30s" "rc=1 fast" "$(printf '%s\n' "$refused" | sed -nE 's/.*rc=([0-9]+) took=([0-9]+).*/\1 \2/p' | awk '{print "rc=" $1 ($2 < 10 ? " fast" : " slow")}')"
# A closed tunnel's port accepts nothing: a caller whose pick lands on a port an earlier, closed tunnel used (the
# pick is the real loopback's, pid-derived, so under a parallel run's pid churn it can) still opens its own forward.
# The stub once kept such a port "open" for good, and the refused ssh above read as prod answering, rc 0 (2026-11-30).
stale="$(cut -d: -f1 "$scratch/ssh-forwards" | head -1)"
on_stale="$(PROD_TUNNEL_PORT="$stale" PATH="$scratch/refusing:$PATH" bash -c '. "'"$HERE"'/prod-tunnel.sh"; ensure_prod_tunnel; echo "rc=$?"' 2>&1)"
check "a port an earlier, closed tunnel used is not prod answering" "rc=1" "$(printf '%s\n' "$on_stale" | grep -o 'rc=[0-9]*')"
# THE CUTOVER BUG (2026-08-29): a stale `flyctl proxy` kept accepting on the port while the machine behind it was
# stopped, and a bare TCP check called it healthy -- every change stream then died with ECONNRESET, 420 in a row with
# nothing naming the tunnel. A port that accepts while nothing answers behind it is not healthy, is someone else's, and
# is never bound over, adopted or killed.
# shellcheck disable=SC2016
dead="$(PATH="$scratch/refusing:$PATH" bash -c '
  . "'"$HERE"'/prod-tunnel.sh"
  TUNNEL_PROBE_URI="mongodb://u:p@127.0.0.1:27017/x?serverSelectionTimeoutMS=10000"
  nc() { return 0; }; mongosh_at() { return 1; }; ssh() { echo ssh-called; }
  prod_tunnel_answers && echo healthy
  ensure_prod_tunnel >/dev/null 2>&1 && echo ensured
  echo "pid=[$PROD_TUNNEL_PID]"; close_prod_tunnel && echo closed')"
check "a port held with a dead backend is not healthy, not ensured, never ssh'd over, adopted or killed" \
  "pid=[] closed" "$(printf '%s\n' "$dead" | paste -sd' ' -)"
# Where the tunnel points is configuration (not a secret): an environment variable over mongo-1's committed address.
check "the ssh target defaults to mongo-1 and is overridable by the environment" "root@178.105.221.61 root@override" \
  "$(bash -c '. "'"$HERE"'/prod-tunnel.sh"; unset KINOWO_MONGO_SSH; echo "$(prod_tunnel_target) $(KINOWO_MONGO_SSH=root@override prod_tunnel_target)"')"
spec_summary
