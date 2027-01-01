#!/usr/bin/env bash
# Purpose: Build and open the DevPanel floating palette: mobile-tools' shared panel over tools/devpanel/devpanel.json
# Arguments pass through, e.g. `./runDevPanel.sh --no-open` to build without opening.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tools="$("$here/scripts/mobile-tools-root.sh")"
exec bash "$tools/devpanel/build.sh" "$here/tools/devpanel/devpanel.json" "$@"
