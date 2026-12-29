#!/usr/bin/env bash
# Purpose: Run a command and prefix each output line with the seconds since it started, so a log shows its phases
# Run a command, prefixing each line of its output (stdout and stderr) with `[+<seconds>s]` since it started; exits with
# the command's status.  Used for the mutation job's sbt (`--sbt`), whose log would otherwise carry no times: the
# compile, the initial test run and the mutant runs are told apart by their stamps (docs/design/mutation-speedup.md).
#
#   stamp-lines.sh <command> [args...]
set -uo pipefail
[ "$#" -gt 0 ] || { echo "usage: $0 <command> [args...]" >&2; exit 64; }
start=$SECONDS
"$@" 2>&1 | while IFS= read -r line; do printf '[+%ss] %s\n' "$((SECONDS - start))" "$line"; done
exit "${PIPESTATUS[0]}"
