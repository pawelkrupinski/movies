#!/usr/bin/env bash
# Purpose: A MongoDB of the caller's own: a single-node replica set on a free port, its data in a temporary directory, removed when the caller ends
# A MongoDB of the caller's OWN, for the shell tools that SOURCE this (scripts/it-local.sh): scripts/own_mongod.py is the
# tool, its header says what it does, and why. Sourcing this defines functions only. bash 3.2.
#
#   own_mongod_start <tag>   -> starts it; sets OWN_MONGOD_URI (mongodb://127.0.0.1:<port>/?directConnection=true),
#                               OWN_MONGOD_PORT, OWN_MONGOD_DATA and OWN_MONGOD_PID. Fails (non-zero, said on stderr) when
#                               no mongod or mongosh is installed, or the server is not ours or never becomes PRIMARY --
#                               its pid and directory are set then too, for own_mongod_stop.
#   own_mongod_stop          -> stops it and removes its data; safe to call twice, and before a start. The caller's
#                               EXIT/INT/TERM trap calls it.

# shellcheck disable=SC2034 # the variables are the sourcing tool's: it reads them after own_mongod_start
OWN_MONGOD_PID="" OWN_MONGOD_DATA="" OWN_MONGOD_PORT="" OWN_MONGOD_URI=""
OWN_MONGOD_TOOL="$(dirname "${BASH_SOURCE[0]}")/own_mongod.py"

own_mongod_start() {
    local state status=0
    state="$(mktemp "${TMPDIR:-/tmp}/own-mongod-state.XXXXXX")" || return 1
    python3 "$OWN_MONGOD_TOOL" start "${1:-own}" "$state" || status=$?
    read -r OWN_MONGOD_PID OWN_MONGOD_DATA OWN_MONGOD_PORT < "$state" || true
    rm -f "$state"
    [ -z "$OWN_MONGOD_PORT" ] || OWN_MONGOD_URI="mongodb://127.0.0.1:$OWN_MONGOD_PORT/?directConnection=true"
    return "$status"
}

own_mongod_stop() {
    [ -z "$OWN_MONGOD_PID$OWN_MONGOD_DATA" ] || python3 "$OWN_MONGOD_TOOL" stop "$OWN_MONGOD_PID" "$OWN_MONGOD_DATA"
    OWN_MONGOD_PID="" OWN_MONGOD_DATA=""
}
