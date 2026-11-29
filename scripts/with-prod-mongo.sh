#!/usr/bin/env bash
# Purpose: Run one command against prod Mongo from a laptop: the credential from the Touch ID vault, the connection through the ssh tunnel
# Run one command against PROD Mongo from a laptop: the credential from the Touch ID vault, the
# connection through the ssh tunnel.
#
#   scripts/with-prod-mongo.sh [--root | --both] <command...>
#   e.g. scripts/with-prod-mongo.sh sbt 'worker/Test/runMain scripts.ReapOrphanedFilmRows'
#
# What the command gets, in its environment:
#   MONGODB_URI     the vault's MONGODB_URI (with --root: MONGO_ROOT_URI) rewritten to the tunnel —
#                   127.0.0.1:<port>, directConnection=true, credentials / db path / other params kept
#                   (prod_tunnel.py's tunnel_uri). The vault holds the in-cluster address, which a
#                   laptop cannot reach.
#   MONGO_ROOT_URI  with --both only: MONGODB_URI stays the APP's, and the root credential comes too,
#                   rewritten to the SAME tunnel. For a job that needs both users (scripts/mongo-grants,
#                   scripts/fleet-db-finish): one `secrets run`, one Touch ID and one tunnel instead of
#                   one of each per step.
#   MONGODB_DB      as already set, else `kinowo` (Poland's database).
#
# The secret comes from the environment when it is already set (a caller that exported it) and from
# the vault otherwise: this script re-runs itself under `secrets run movies MONGODB_URI` (one Touch
# ID; --both asks for the two keys in that same one run). There is no .env.local any more (2026-10-09). The tunnel is scripts/lib/mongo/prod_tunnel.py's: an ssh forward
# to mongo-1 (KINOWO_MONGO_SSH overrides the target), reused when one already answers.
#
# The command runs as a CHILD of prod_tunnel.py: a tunnel it opened is closed when the command
# ends instead of being left behind as a stray ssh.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/vault-env.sh
. "$HERE/vault-env.sh"

keys=(MONGODB_URI)
flags=()
case "${1:-}" in
  --root) keys=(MONGO_ROOT_URI); flags=(--root); shift ;;
  --both) keys=(MONGODB_URI MONGO_ROOT_URI); flags=(--both); shift ;;
esac
[ $# -gt 0 ] || { echo "usage: $0 [--root | --both] <command...>" >&2; exit 2; }

# `${flags[@]+…}`: bash 3.2 (macOS's /bin/bash) calls an empty array unbound under `set -u`.
ensure_vault_env "${keys[@]}" -- "$BASH" "$0" ${flags[@]+"${flags[@]}"} "$@" || exit 1

# The tunnel and the command are scripts/lib/mongo/prod_tunnel.py's `with`: the vault's URIs rewritten to a free local port,
# one ssh forward opened for the command's length and closed after it (the tunnel's own lines on stderr, the command's stdout
# its own), MONGODB_DB defaulting to kinowo. The command's exit status is this script's.
exec python3 -B "$HERE/lib/mongo/prod_tunnel.py" with ${flags[@]+"${flags[@]}"} "$@"
