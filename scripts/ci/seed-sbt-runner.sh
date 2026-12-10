#!/bin/sh
# Purpose: Put the pinned sbt runner into the runner's tool cache, where sbt/setup-sbt looks first (a name for seed_sbt_runner.py)
# The name the workflows and actions run: scripts/ci/seed_sbt_runner.py is the tool, its header says what it does.
exec python3 -B "$(dirname "$0")/seed_sbt_runner.py" "$@"
