#!/usr/bin/env bash
# Purpose: The shell face of how a laptop reaches prod Mongo: prod_tunnel_uri, prod_tunnel_free_port and mongosh_at, over the Python tool
# Sourced by the shell scripts that only need the URI rewrite or mongosh: scripts/lib/mongo/prod_tunnel.py is the tool, its
# header says why an ssh forward, why a port of each caller's own and the rest. The forward itself is that file's `run` and `with`
# commands (with-prod-mongo.sh, identity_capture.py, identity_calibrate.py call them); the shell forward (ensure_prod_tunnel,
# close_prod_tunnel, prod_tunnel_run, ...) is frozen in prod-tunnel.sh-legacy and defined here only when KINOWO_PROD_TUNNEL_LEGACY=1.
# Sourcing defines functions only. bash 3.2.
#
#   prod_tunnel_uri <uri>      the laptop's URI for a prod one (the free port of $PROD_TUNNEL_PORT, else a pid-derived one)
#   prod_tunnel_free_port      the port this caller's tunnel binds
#   mongosh_at URI ARGS...     `mongosh URI ARGS...` with the URI kept off mongosh's command line (mongosh-at.sh)
# shellcheck source=scripts/vault-env.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/vault-env.sh"
PROD_TUNNEL_PY="$(cd "$(dirname "${BASH_SOURCE[0]}")/../lib" && pwd)/mongo/prod_tunnel.py"
MONGOSH_AT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/mongosh-at.sh"
prod_tunnel_uri() { python3 -B "$PROD_TUNNEL_PY" uri --pid $$ ${PROD_TUNNEL_PORT:+--pin "$PROD_TUNNEL_PORT"} "$1"; }
prod_tunnel_free_port() { python3 -B "$PROD_TUNNEL_PY" free-port --pid $$ ${PROD_TUNNEL_PORT:+--pin "$PROD_TUNNEL_PORT"}; }
mongosh_at() { "$MONGOSH_AT" "$@"; }
# shellcheck source=scripts/local-mirror/prod-tunnel.sh-legacy
[ "${KINOWO_PROD_TUNNEL_LEGACY:-}" != 1 ] || . "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/prod-tunnel.sh-legacy"
