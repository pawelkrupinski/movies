#!/bin/sh
# Purpose: Boot FixtureServerMain in the background, wait for the port it writes, and relaunch it if it exits before writing one
# The name its callers run: .github/scripts/fixture_server.py is the tool (its header says what it does, and why).
exec python3 -B "$(dirname "$0")/fixture_server.py" "$@"
