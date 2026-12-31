#!/bin/sh
# Purpose: Regenerate the identity resolver's calibrated evidence model from data
# The name its callers run (the design doc; the identity-decorations workflow was removed 2026-12-31): scripts/identity_calibrate.py is the tool (`--help`).
exec python3 -B "$(dirname "$0")/identity_calibrate.py" "$@"
