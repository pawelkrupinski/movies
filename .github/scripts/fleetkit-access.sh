#!/usr/bin/env bash
# Purpose: Gives a CI job ssh access to the private fleetkit, and to mobile-tools when asked, with their deploy keys
# Gives a CI job ssh access to github.com with the fleetkit deploy key, so the `npm ci` of
# infra/version-dashboard and nix's evaluation of infra/flake.nix can fetch the dependency both name
# (`git+ssh://git@github.com/bitcashier/fleetkit.git`). With the argument `mobile-tools`, the same for
# pawelkrupinski/mobile-tools, which only that `npm ci` fetches.
#
# WHY DEPLOY KEYS. Both are private and in the bitcashier org: this repository's job token cannot read
# them. FLEETKIT_DEPLOY_KEY is the private half of a READ-ONLY deploy key on bitcashier/fleetkit
# (Settings -> Deploy keys, "movies-ci"), so the secret reads that one repository and nothing else;
# MOBILE_TOOLS_DEPLOY_KEY likewise on pawelkrupinski/mobile-tools. Rotate: new key pair, replace the deploy
# key and the secret.
#
# WHY TWO HOST NAMES. GitHub takes a deploy key for one repository only, and accepts the first key ssh
# offers whatever repository is asked for next: two keys under `Host github.com` would refuse one of the
# two. So github.com carries fleetkit's key, `github-mobile-tools` (the same server) mobile-tools', and
# git rewrites mobile-tools' URLs to that name.
#
# Each host block is github.com:22 as `git`, pinned to GitHub's published ed25519 host key (api.github.com/meta).
#
# Usage: FLEETKIT_DEPLOY_KEY=<private key> [MOBILE_TOOLS_DEPLOY_KEY=<private key>] fleetkit-access.sh [mobile-tools]
# Env: HOME (where ~/.ssh and ~/.gitconfig are written).
set -euo pipefail

host=github.com
port=22
user=git
host_key='ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl'
ssh_dir="$HOME/.ssh"

# require_key <secret's name> <its value> <repository>
require_key() {
  [ -z "$2" ] || return 0
  echo "::error title=No $3 deploy key::$1 is empty, so nothing here can fetch bitcashier/$3. Add the repository secret (read-only deploy key on bitcashier/$3)." >&2
  exit 1
}

# reach <repository> <its deploy key> <the name ssh knows the server by>
reach() {
  local key="$ssh_dir/$1_deploy" known="$ssh_dir/$1_known_hosts"
  ( umask 077; printf '%s\n' "$2" > "$key" )
  printf '%s %s\n' "$host" "$host_key" > "$known"
  cat >> "$ssh_dir/config" <<EOF

Host $3
    HostName $host
    Port $port
    User $user
    IdentityFile $key
    IdentitiesOnly yes
    UserKnownHostsFile $known
    StrictHostKeyChecking yes
    BatchMode yes
    # Ask for the one key pinned, not the RSA or ECDSA github.com would otherwise offer first.
    HostKeyAlgorithms ssh-ed25519
EOF
  echo "$host:$port with the $1 deploy key"
}

require_key FLEETKIT_DEPLOY_KEY "${FLEETKIT_DEPLOY_KEY:-}" fleetkit
if [ "${1:-}" = mobile-tools ]; then require_key MOBILE_TOOLS_DEPLOY_KEY "${MOBILE_TOOLS_DEPLOY_KEY:-}" mobile-tools; fi

mkdir -p "$ssh_dir"
chmod 700 "$ssh_dir"
reach fleetkit "$FLEETKIT_DEPLOY_KEY" "$host"
if [ "${1:-}" = mobile-tools ]; then
  reach mobile-tools "$MOBILE_TOOLS_DEPLOY_KEY" github-mobile-tools
  # npm asks for either spelling of the URL.
  for url in "ssh://$user@$host/pawelkrupinski/mobile-tools" "$user@$host:pawelkrupinski/mobile-tools"; do
    git config --file "$HOME/.gitconfig" --add url."ssh://$user@github-mobile-tools/pawelkrupinski/mobile-tools".insteadOf "$url"
  done
fi
chmod 600 "$ssh_dir/config"
