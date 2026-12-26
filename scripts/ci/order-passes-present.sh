#!/usr/bin/env bash
# Purpose: Are both corpus files the order comparison reads present in <dir>?
# order-passes-present.sh <dir> <passes> <row> <country>: are both corpus files the order comparison reads there?
#
# the `order-independence-p01|p12` jobs (.github/actions/order-compare) reads pass<N>.bin.gz (ReplayCorpusFile) for each pass of
# <passes> ("0,1"), written by the row's pass jobs (`<row>-pass<N>`), which upload theirs only when their suite
# passed. A pass job that died -- ci-runner's OOM killing it with exit 137, Verify scrape recording #14 -- left
# its file out, and the comparison then failed as a TEST (NoSuchFileException at ReplayCorpusFile), a red with no
# order finding in it. So the comparison runs only when both files are here; otherwise this names the pass row
# that did not finish, as the leg's verdict ($RUNNER_TEMP/leg-verdict-why) and as an ::error::, and exits 1.
# THE CAUSE comes with it: the pass row posted its own as its commit status ("<row>-pass<N> (<country>) FAILED: <cause>",
# leg-verdict.sh), read here for this run alone. A cause outside the code ("UNKNOWN: ...", suite_ceiling.py) is this row's
# too: Identity model convergence #2258's comparison was a red of its own over a pass on throttled cores. No status, or an
# API that does not answer (GH_TOKEN reads it; gh's own error stays in the log): the row alone is named.
# Tested by scripts/ci/order-passes-present-test.sh.
set -uo pipefail
dir=${1:?usage: order-passes-present.sh <dir> <passes> <row> <country>}
passes=${2:?usage: order-passes-present.sh <dir> <passes> <row> <country>}
row=${3:?usage: order-passes-present.sh <dir> <passes> <row> <country>}
country=${4:?usage: order-passes-present.sh <dir> <passes> <row> <country>}

# The cause a pass row's status gives, newest first; empty when it gave none.
cause_of() {
    CONTEXT="${GITHUB_WORKFLOW:-} / $1 ($country)" RUN="/runs/${GITHUB_RUN_ID:-}" \
        gh api "repos/${GITHUB_REPOSITORY:-}/commits/${GITHUB_SHA:-}/statuses?per_page=100" --paginate \
        --jq '.[] | select(.context == env.CONTEXT and (.target_url | endswith(env.RUN))) | .description' \
        | sed -n '1s/^.* FAILED: //p'
}

missing=()
IFS=, read -r -a wanted <<< "$passes"
for pass in "${wanted[@]}"; do
    [ -s "$dir/pass$pass.bin.gz" ] || missing+=("$row-pass$pass")
done
[ "${#missing[@]}" = 0 ] && exit 0

why="pass row(s) ${missing[*]} did not finish (no corpus file): the order comparison was not run"
cause=$(cause_of "${missing[0]}")
case "$cause" in
    "UNKNOWN: "*) why="$cause -- $why" ;;
    "")           why="$why -- read that row's own failure" ;;
    *)            why="$why -- $cause" ;;
esac
echo "::error::$why"
[ -n "${RUNNER_TEMP:-}" ] && echo "$why" > "$RUNNER_TEMP/leg-verdict-why"
exit 1
