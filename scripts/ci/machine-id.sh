#!/bin/sh
# Purpose: Which machine this job ran on, as a log line and a metrics line (a name for machine_id.py)
# The name the job-telemetry action runs: scripts/ci/machine_id.py is the tool, its header says what it does.
exec python3 -B "$(dirname "$0")/machine_id.py" "$@"
