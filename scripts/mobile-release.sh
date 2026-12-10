#!/bin/sh
# Purpose: Cut a mobile release: one version, one branch, both platforms
# The name its callers run: scripts/mobile_release.py is the tool (its header says what it does, and why).
exec python3 -B "$(dirname "$0")/mobile_release.py" "$@"
