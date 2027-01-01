#!/usr/bin/env bash
# Purpose: Print the shared mobile-tools checkout: MOBILE_TOOLS_ROOT if set, else the one beside this repository, else ~/projects/mobile-tools
# A private repository, on the laptop only: no CI job has it. Exit 2 when it is not there.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tools="${MOBILE_TOOLS_ROOT:-}"
if [[ -z "$tools" ]]; then
  # The git directory every worktree shares is the main checkout's, so this works from a worktree too.
  checkout="$(dirname "$(git -C "$here" rev-parse --path-format=absolute --git-common-dir)")"
  tools="$(dirname "$checkout")/mobile-tools"
  [[ -d "$tools/tools" ]] || tools="$HOME/projects/mobile-tools"
fi
if [[ ! -d "$tools/tools/mobile_tools" || ! -f "$tools/devpanel/build.sh" ]]; then
  echo "no shared mobile tools under $tools -- clone pawelkrupinski/mobile-tools there or set MOBILE_TOOLS_ROOT" >&2
  exit 2
fi
echo "$tools"
