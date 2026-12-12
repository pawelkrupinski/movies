#!/usr/bin/env bash
# Self-test for scripts/hooks/amend-guard (run by pre-commit): `git commit --amend` is refused for a commit origin holds or the
# landing queue lists (fake agentctl), allowed for one neither has, and a plain commit is never slowed.
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
# shellcheck source=scripts/scratch-git.sh
. "$REPO_ROOT/scripts/scratch-git.sh"

testroot="$(cd "$(mktemp -d)" && pwd -P)"; trap 'rm -rf "$testroot"' EXIT
fails=0
check() { # <what> <expected> <actual>
  if [ "$2" = "$3" ]; then printf '  \033[32m✓\033[0m %s\n' "$1"
  else printf '  \033[31m✗\033[0m %s\n      expected: %s\n      actual:   %s\n' "$1" "$2" "$3"; fails=$((fails + 1)); fi
}

export ALLOW_ROOT_COMMIT=1 # the scratch clone is a root checkout; the amend guard runs before that refusal
origin="$testroot/origin.git"; repo="$testroot/repo"
scratch_repo "$origin" --bare -b main
scratch_repo "$repo" -b main
scratch_git "$repo" remote add origin "$origin"
mkdir -p "$repo/scripts/hooks"
cp "$REPO_ROOT/scripts/hooks/amend-guard" "$REPO_ROOT/scripts/hooks/pre-commit" "$repo/scripts/hooks/"
mkdir -p "$repo/scripts/lib/processes" && cp "$REPO_ROOT/scripts/lib/processes/machine.py" "$repo/scripts/lib/processes/" # the hook's one import
printf 'scripts/\nqueue.txt\n' >> "$repo/.git/info/exclude"
scratch_git "$repo" config core.hooksPath scripts/hooks
echo a > "$repo/a.txt"; scratch_git "$repo" add -A; scratch_git "$repo" commit -qm base
scratch_git "$repo" push -q origin main
scratch_git "$repo" fetch -q origin
head_of() { scratch_git "$repo" rev-parse HEAD; }

# the queue as a fake agentctl: `land status` prints queue.txt
printf '#!/bin/sh\ncat "%s/queue.txt"\n' "$testroot" > "$testroot/agentctl"; chmod +x "$testroot/agentctl"
export ALLOW_ROOT_COMMIT=1 # the scratch clone is a root checkout; the amend guard runs before that refusal
: > "$testroot/queue.txt"; export AGENTCTL="$testroot/agentctl"

amend() { scratch_git "$repo" commit -q --amend -m "$1" 2>&1; }
subject() { scratch_git "$repo" log -1 --format=%s; }

out="$(amend "on origin")"
check "amending a commit origin/main holds is refused" base "$(subject)"
check "...saying to add a new commit" 1 "$(printf '%s\n' "$out" | grep -c 'Add a NEW commit')"

echo b >> "$repo/a.txt"; scratch_git "$repo" commit -qam "local only"
amend "reworded" > /dev/null
check "a commit neither queued nor on origin amends freely" reworded "$(subject)"

printf '20261203-1-lane  queued  /x/wt  %s\n' "$(head_of | cut -c1-10)" > "$testroot/queue.txt"
out="$(amend "after queueing")"
check "amending a commit the landing queue lists is refused" reworded "$(subject)"
check "...naming the queue entry" 1 "$(printf '%s\n' "$out" | grep -c '20261203-1-lane')"
KINOWO_ALLOW_AMEND=1 amend "on purpose" > /dev/null
check "KINOWO_ALLOW_AMEND=1 amends on purpose" "on purpose" "$(subject)"

echo c >> "$repo/a.txt"; scratch_git "$repo" commit -qam "a plain commit while queued"
check "a plain commit is never refused" "a plain commit while queued" "$(subject)"

# THE COST of a plain commit, with the hook against without it: CPU time, the commits' and every process they start. Wall time
# read the host's load, not the hook (Tool self-tests #1005: 1390 ms against 200 beside seven other tests on a busy runner, the
# whole of this test 2 s on a quiet one). What CPU time cannot see is a wait, and agentctl is the hook's one slow call: never asked.
ten_commits() { local i; for i in 1 2 3 4 5 6 7 8 9 10; do echo "$i" >> "$repo/a.txt"; scratch_git "$repo" commit -qam "t$i"; done; }
cpu_ms() { local TIMEFORMAT='%3U %3S'; { time ten_commits > /dev/null 2>&1; } 2>&1 | tr -d ',.' | awk '{ print $1 + $2 }'; }
printf '#!/bin/sh\necho asked >> "%s/asked.txt"\n' "$testroot" > "$testroot/agentctl"
with="$(cpu_ms)"; scratch_git "$repo" config core.hooksPath /dev/null; without="$(cpu_ms)"
echo "  10 plain commits: ${with} ms of CPU with the hook, ${without} ms without"
# The hook is two Python starts a commit (pre-commit, amend-guard): ~50 ms of CPU on a Mac, ~103 on ci-runner's Linux
# (precommit-check #3774: 1090 against 64), so the old 1 s bound for ten sat on Linux's own cost and failed a landing.
# 2 s still refuses what it guards against -- a heavy step in every commit -- and the next check sees agentctl asked.
check "10 plain commits cost under 2 s of CPU more with the hook" 1 "$([ $((with - without)) -lt 2000 ] && echo 1 || echo 0)"
check "...and ask the landing queue nothing" no "$([ -e "$testroot/asked.txt" ] && echo yes || echo no)"

if [ "$fails" -ne 0 ]; then echo "amend-guard: $fails failed"; exit 1; fi
echo "amend-guard: all checks passed"
