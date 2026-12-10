#!/bin/sh
# Purpose: End every JVM an earlier step left running in this build
# The name its callers run: scripts/ci/stop_stray_sbt.py is the tool (its header says what it does, and why).
exec python3 -B "$(dirname "$0")/stop_stray_sbt.py" "$@"
