#!/usr/bin/env bash
# Purpose: Build and open the DevPanel floating palette: the shared panel (pawelkrupinski/devpanel) over tools/devpanel/devpanel.json
# Arguments pass through, e.g. `./runDevPanel.sh --no-open` to build without opening.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
panel="$("$here/scripts/devpanel-home.sh")"
exec bash "$panel/build.sh" "$here/tools/devpanel/devpanel.json" "$@"
