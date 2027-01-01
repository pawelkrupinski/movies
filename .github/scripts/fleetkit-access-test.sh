#!/usr/bin/env bash
# fleetkit-access.sh against a scratch HOME: the github.com host block it writes carries the deploy
# key and the pinned host key npm ci's git+ssh://git@github.com/bitcashier/fleetkit.git needs, and an
# empty secret fails loudly instead of leaving npm ci to fail on a refused key.
# Run: bash .github/scripts/fleetkit-access-test.sh
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
. "$REPO_ROOT/scripts/shell-spec.sh"
. "$REPO_ROOT/scripts/scratch-git.sh"

printf '\033[36m▸\033[0m fleetkit-access.sh\n'

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
script="$REPO_ROOT/.github/scripts/fleetkit-access.sh"

HOME="$work/home" FLEETKIT_DEPLOY_KEY="-----BEGIN OPENSSH PRIVATE KEY-----
fake
-----END OPENSSH PRIVATE KEY-----" bash "$script" >/dev/null 2>&1
check "a key writes the host block" "0" "$?"

# Read from the `Host github.com` block itself: the script-test container has no ssh client for
# `ssh -G`, and the CI run's own fetch is what proves the connection.
field_of() { awk -v h="$2" -v k="$3" '$1 == "Host" { inside = ($2 == h) } inside && $1 == k { print $2; exit }' "$work/$1/.ssh/config"; }
field() { field_of home github.com "$1"; }
check "the block reaches github.com" "github.com" "$(field HostName)"
check "...on port 22" "22" "$(field Port)"
check "...as git" "git" "$(field User)"
check "...with the deploy key" "$work/home/.ssh/fleetkit_deploy" "$(field IdentityFile)"
check "and that key alone" "yes" "$(field IdentitiesOnly)"
check "against the pinned host key" "$work/home/.ssh/fleetkit_known_hosts" "$(field UserKnownHostsFile)"
check "refusing an unknown host key" "yes" "$(field StrictHostKeyChecking)"
check "...pinned to GitHub's ed25519 host key, under the bare name ssh looks port 22 up by" "github.com ssh-ed25519" "$(cut -d' ' -f1,2 "$work/home/.ssh/fleetkit_known_hosts")"
check "...and only that algorithm" "ssh-ed25519" "$(field HostKeyAlgorithms)"
check "the key is private to its owner" "600" "$(stat -c '%a' "$work/home/.ssh/fleetkit_deploy" 2>/dev/null || stat -f '%Lp' "$work/home/.ssh/fleetkit_deploy")"
check "the key is written whole" "fake" "$(sed -n 2p "$work/home/.ssh/fleetkit_deploy")"

HOME="$work/empty" FLEETKIT_DEPLOY_KEY="" bash "$script" >/dev/null 2>"$work/err"
check "an empty secret fails" "1" "$?"
check "and says which secret" "yes" "$(grep -q 'FLEETKIT_DEPLOY_KEY is empty' "$work/err" && echo yes || echo no)"
check "and writes no host block" "no" "$([ -e "$work/empty/.ssh/config" ] && echo yes || echo no)"

# With mobile-tools: each repository is reached with its own key, and only mobile-tools' URLs move to the second name.
HOME="$work/both" FLEETKIT_DEPLOY_KEY=fleet MOBILE_TOOLS_DEPLOY_KEY=mobile bash "$script" mobile-tools >/dev/null 2>&1
check "two keys write two host blocks" "0" "$?"
key_of() { cat "$(field_of both "$1" IdentityFile)"; }
check "github.com keeps fleetkit's key, the second name has mobile-tools'" "fleet mobile" "$(key_of github.com) $(key_of github-mobile-tools)"
check "the second name is the same server, with its one key and the pinned host key" "github.com yes yes" \
  "$(field_of both github-mobile-tools HostName) $(field_of both github-mobile-tools IdentitiesOnly) $(field_of both github-mobile-tools StrictHostKeyChecking)"
asked() { GIT_CONFIG_GLOBAL="$work/both/.gitconfig" scratch_git "$work" ls-remote --get-url "$1"; }
for url in ssh://git@github.com/pawelkrupinski/mobile-tools.git git@github.com:pawelkrupinski/mobile-tools.git; do
  check "git fetches $url through the second name" "ssh://git@github-mobile-tools/pawelkrupinski/mobile-tools.git" "$(asked "$url")"
done
check "fleetkit's URL stays" "ssh://git@github.com/bitcashier/fleetkit.git" "$(asked ssh://git@github.com/bitcashier/fleetkit.git)"
check "without the argument no URL is rewritten" "no" "$([ -e "$work/home/.gitconfig" ] && echo yes || echo no)"
HOME="$work/half" FLEETKIT_DEPLOY_KEY=fleet MOBILE_TOOLS_DEPLOY_KEY="" bash "$script" mobile-tools >/dev/null 2>"$work/err"
check "an empty second secret fails, named, before anything is written" "1 yes no" \
  "$? $(grep -q 'MOBILE_TOOLS_DEPLOY_KEY is empty' "$work/err" && echo yes || echo no) $([ -e "$work/half/.ssh" ] && echo yes || echo no)"

spec_summary
