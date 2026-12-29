#!/usr/bin/env bash
# stamp-lines.sh: every line stamped, stderr included, the command's status kept.
# Run: bash scripts/ci/stamp-lines-test.sh
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
. "$REPO_ROOT/scripts/shell-spec.sh"

printf '\033[36m▸\033[0m stamp-lines.sh\n'
script="$REPO_ROOT/scripts/ci/stamp-lines.sh"
check "a line of stdout is stamped" "[+0s] hello" "$("$script" echo hello)"
check "a line of stderr is stamped too" "[+0s] oops" "$("$script" bash -c 'echo oops >&2')"
check "the time of a later line counts from the start" "[+1s] late" "$("$script" bash -c 'sleep 1; echo late')"
"$script" bash -c 'exit 3' > /dev/null; check "the command's status is kept" "3" "$?"
"$script" > /dev/null 2>&1; check "no command is a usage error" "64" "$?"

spec_summary
