#!/usr/bin/env bash
# Purpose: Print the shared DevPanel checkout: DEVPANEL_HOME if set, else ~/projects/devpanel
# pawelkrupinski/devpanel, checked out on the laptop only: no CI job has it. Exit 2 when it is not there.
set -euo pipefail
panel="${DEVPANEL_HOME:-$HOME/projects/devpanel}"
if [[ ! -f "$panel/build.sh" ]]; then
  echo "no shared DevPanel under $panel -- clone pawelkrupinski/devpanel there or set DEVPANEL_HOME" >&2
  exit 2
fi
echo "$panel"
