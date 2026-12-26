#!/usr/bin/env bash
# check() evals its condition, so it is quoted unexpanded and $code is read there
# shellcheck disable=SC2016,SC2034
# Self-test for scripts/ci/order-passes-present.sh.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd)
tool="$here/order-passes-present.sh"
work=$(mktemp -d); trap 'rm -rf "$work"' EXIT
fail=0
check() { if eval "$2"; then echo "ok - $1"; else echo "not ok - $1"; fail=1; fi; }

# A gh whose statuses answer is a file run through the caller's own --jq filter; no file: the API does not answer.
mkdir -p "$work/bin"
cat > "$work/bin/gh" <<'EOF'
#!/usr/bin/env bash
while [ $# -gt 0 ]; do [ "$1" = --jq ] && filter=$2; shift; done
[ -s "$STATUSES" ] && jq -r "$filter" "$STATUSES"
EOF
chmod +x "$work/bin/gh"
export PATH="$work/bin:$PATH" STATUSES="$work/statuses.json" GITHUB_REPOSITORY=o/r GITHUB_SHA=abc GITHUB_RUN_ID=2258 \
    GITHUB_WORKFLOW="Identity model convergence"

mkdir -p "$work/both" "$work/one" "$work/rt"
echo x > "$work/both/pass0.bin.gz"; echo x > "$work/both/pass1.bin.gz"
echo x > "$work/one/pass1.bin.gz"     # Verify scrape recording #14: p01-pass0 OOM-killed, only pass1 arrived

RUNNER_TEMP="$work/rt" "$tool" "$work/both" 0,1 order-independence-p01 united-states > "$work/out" 2>&1; code=$?
check "both passes present: the comparison runs (exit 0)" '[ "$code" = 0 ]'
check "both passes present: no verdict written" '[ ! -e "$work/rt/leg-verdict-why" ]'

RUNNER_TEMP="$work/rt" "$tool" "$work/one" 0,1 order-independence-p01 united-states > "$work/out" 2>&1; code=$?
check "a pass missing: refused (exit 1)" '[ "$code" = 1 ]'
check "a pass missing: the ::error:: names the row that did not finish" 'grep -q "^::error::pass row(s) order-independence-p01-pass0 did not finish" "$work/out"'
check "a pass missing: the leg verdict names it" 'grep -q "order-independence-p01-pass0 did not finish" "$work/rt/leg-verdict-why"'
check "a pass missing: the present pass is not named" '! grep -q "pass1" "$work/rt/leg-verdict-why"'

RUNNER_TEMP="$work/rt" "$tool" "$work/none" 1,2 order-independence-p12 united-states > "$work/out" 2>&1; code=$?
check "no directory at all: both passes named" '[ "$code" = 1 ] && grep -q "order-independence-p12-pass1 order-independence-p12-pass2" "$work/out"'

: > "$work/one/pass0.bin.gz"
RUNNER_TEMP="$work/rt" "$tool" "$work/one" 0,1 order-independence-p01 united-states > "$work/out" 2>&1; code=$?
check "an empty pass file counts as missing" '[ "$code" = 1 ]'

# The pass row's own cause, off its commit status (Identity model convergence #2258: a pass on throttled cores).
status() { printf '{"context":"%s","target_url":"https://github.com/o/r/actions/runs/%s","description":"%s"}' "$1" "$2" "$3"; }
pass0="Identity model convergence / order-independence-p01-pass0 (united-states)"
said() { rm -f "$work/rt/leg-verdict-why"; echo "[$1]" > "$STATUSES"; RUNNER_TEMP="$work/rt" "$tool" "$work/one" 0,1 order-independence-p01 united-states > "$work/out" 2>&1; }
throttled="order-independence-p01-pass0 (united-states) FAILED: UNKNOWN: runner's cores throttled to 608 MHz, 30-min suite ceiling"
said "$(status "$pass0" 2258 "$throttled"),$(status "$pass0" 2258 "an older attempt FAILED: something else")"
check "a pass lost to its runner: the comparison is UNKNOWN too, with the cause" 'grep -q "^::error::UNKNOWN: runner.s cores throttled to 608 MHz, 30-min suite ceiling -- pass row(s) order-independence-p01-pass0 did not finish" "$work/out"'
check "a pass lost to its runner: the leg verdict says so" 'grep -q "^UNKNOWN: runner.s cores throttled" "$work/rt/leg-verdict-why"'
said "$(status "$pass0" 2258 "order-independence-p01-pass0 (united-states) FAILED: seed 7: divergences")"
check "any other cause is quoted, never UNKNOWN" 'grep -q "^::error::pass row(s) .* was not run -- seed 7: divergences" "$work/out"'
said "$(status "$pass0" 2257 "$throttled"),$(status "${pass0/united-states/germany}" 2258 "$throttled")"
check "another run's or another country's status is not this row's cause" 'grep -q "read that row.s own failure" "$work/out" && ! grep -q UNKNOWN "$work/out"'
said "$(status "$pass0" 2258 "order-independence-p01-pass0 (united-states) FAILED")"
check "a status without a cause: the row alone is named" 'grep -q "read that row.s own failure" "$work/out"'
exit "$fail"
