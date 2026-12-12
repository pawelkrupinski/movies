#!/usr/bin/env bash
# shellcheck disable=SC2034 # the fixture's variables are read by the specs that source it
# THE SHARED HARNESS of the pre-push hook's self-tests (sourced, never run on its own): the stub gh,
# the scratch root, and the red gate's fixture. The hook's spec was one ~1,070-line file that ran ~2-5 min on a laptop
# and past run-script-tests' 600 s on a loaded CI host (precommit-check run 3813, load 175, 2026-10-29): its sections
# are five specs now, run side by side with the same assertions -- pre-push-test.sh (the plans, a scratch repository),
# pre-push-area-test.sh (the areas, the drift check, hooksPath, --failure-summary; split off 2026-12-12 at ~260 s, the
# long pole of a precheck's scripttests), pre-push-gate-test.sh (the red gate, script tests, old refs), pre-push-tools-test.sh (the
# known-red baseline, a missing tool, a stall) and pre-push-reuse-test.sh (the reuse) -- each sourcing this file.
set -uo pipefail
# The caller's PREPUSH_SKIP is the PUSH's: a push skipping `redgate` ran this test with the gate skipped in every scratch
# push below, and its red-gate cases failed (2026-10-14). Each case names what it skips itself.
unset PREPUSH_SKIP
# ...and so are the landing check's shares (precommit-check.yml): run inside its `rest` job, PREPUSH_ELSEWHERE=page left
# every scratch push's page set to "the other job", and the page cases failed (landing check run 4059).
unset PREPUSH_ONLY PREPUSH_ELSEWHERE PREPUSH_HEAVY_ROWS
# Every case re-pushes the same scratch trees under different stubs: a stored pass (the hook's REUSE) would answer the
# next case instead of its checks. Reuse is off here, and on only in its own cases, with a cache of their own.
export PREPUSH_NO_REUSE=1
unset PREPUSH_REUSE_DIR
# The checks that run after landing, on Main (the owner, 2026-12-03: pre_push_plan.AFTER_LANDING) are asked for by name
# here, so their cases run them on demand; the default -- none selected -- is held by pre_push_test.py's AfterLandingTest.
export PREPUSH_AFTER_LANDING=all
# run by the hook's scripttests check, it inherits the hook's stall marks (stall-watch): its own stalls are no stall of
# that check
unset KINOWO_STALL_FILE KINOWO_PROGRESS_FILE
# ...and the landing precheck's GitOps mark (scripts/land-precheck exports PREPUSH_GITOPS=1 once it fetched the
# manifests, then runs the script tests): inherited, every scratch push's lint plan took the @gitops specs, and two
# cases failed the precheck that pass on their own (2026-11-09). The cases that want it set it themselves.
unset PREPUSH_GITOPS
unset PREPUSH_GATE_ATTEMPTS
# No bytecode into the checkout: the Python these specs run (the hook's selection, sandbox_copy.py, the scratch repositories'
# tools) imports scripts/lib, and a __pycache__ left there is a leftover the script-tests run's tree check fails as POLLUTE
# (scripts/run-script-tests). run-script-tests exports this to its tests; a spec run by hand or by another caller gets it here.
# `python3 -I` ignores the variable, so every launch of one passes -B beside it (scripts/lib/processes/tool_python.py).
export PYTHONDONTWRITEBYTECODE=1
# The gate's retries come back at once: a failing read is asked 3 times without a pause between.
export PREPUSH_GATE_RETRY_SECONDS=0
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
export REPO_ROOT  # the quoted-heredoc stub gh below sources scratch-git.sh from it
. "$REPO_ROOT/scripts/shell-spec.sh"
# Run by pre-push's `scripttests` check (scripts/run-script-tests), this inherits the GIT_DIR the hook was handed; the scratch
# repositories below would otherwise BE the repository being pushed (it once committed this spec's
# "Spec base" history onto a pushed branch). See scratch-git.sh.
. "$REPO_ROOT/scripts/scratch-git.sh"

# Every case below runs the hook as a push to main, which reads the gating workflows' verdicts first: a stub `gh`
# answers `gh run list --workflow W` from $GH_MAIN / $GH_IMC / $GH_REC (Verify scrape recording; JSON, default none) through the hook's own
# --jq filter, so no case reads the real repository's runs.
# One temporary root for everything below, removed however the spec exits -- the hook runs' own temporary directories
# too (TMPDIR): a failing run keeps its $tmp for its logs, and outside the root a landing check's failure dump (every
# *.log under the hook's TMPDIR) showed the stub runs' logs as if the check had written them (2026-11-19: a missing
# identity.impact traceback, read as the identity selection failing in the check tree).
testroot="$(mktemp -d)"
export TMPDIR="$testroot/tmp"; mkdir -p "$TMPDIR"
ghstub="$testroot/gh"; mkdir -p "$ghstub"
cat > "$ghstub/gh" <<'STUB'
#!/usr/bin/env bash
[ -n "${GH_FAILS:-}" ] && { echo "HTTP 502: Bad Gateway" >&2; exit 1; }
# a gate workflow not on the default branch yet (gh's own words for it)
case " $* " in *" --workflow ${GH_ABSENT:-<none>} "*) echo "could not find any workflows named ${GH_ABSENT}" >&2; exit 1 ;; esac
# a gh that never answers: it records its pid in $GH_HANGS and blocks until something kills it
[ -n "${GH_HANGS:-}" ] && { echo $$ >> "$GH_HANGS"; exec sleep 86400; }
# a gh that answers but says something on stderr first (a deprecation, an update notice)
[ -n "${GH_WARNS:-}" ] && echo "! warning: this gh is old" >&2
# a check that rewrites core.hooksPath of the repository it runs in (what moved the shared config to an absolute path)
[ -n "${GH_REWRITES_HOOKSPATH:-}" ] && { . "$REPO_ROOT/scripts/scratch-git.sh"; scratch_git "$PWD" config core.hooksPath "$GH_REWRITES_HOOKSPATH"; }
# `gh run download RUN -p … -D DIR`: a convergence leg's served takes, as the judgements check fetches them
# `gh run view RUN --json jobs`: a run's jobs, as gating_checks.py report-only reads them
# ...or run RUN's own jobs, $STUB_JOBS_DIR/RUN.json when there is one, through the caller's --jq (the red gate's episode)
if [ "$1 $2" = "run view" ]; then
  rid="$3" jqexpr=""; while [ $# -gt 0 ]; do [ "$1" = --jq ] && jqexpr="$2"; shift; done
  if [ -n "${STUB_JOBS_DIR:-}" ] && [ -f "$STUB_JOBS_DIR/$rid.json" ]; then
    if [ -n "$jqexpr" ]; then jq -r "$jqexpr" "$STUB_JOBS_DIR/$rid.json"; else cat "$STUB_JOBS_DIR/$rid.json"; fi
    exit
  fi
  [ -n "${STUB_JOBS_DIR:-}" ] && { echo "HTTP 404: no run $rid" >&2; exit 1; }
  printf '%s' "${STUB_JOBS:-}"; exit 0
fi
if [ "$1 $2" = "run download" ]; then
  while [ $# -gt 0 ]; do [ "$1" = -D ] && dir="$2"; shift; done
  mkdir -p "$dir/convergence-diagnostics-de-convergence/de-takes"; echo takes > "$dir/convergence-diagnostics-de-convergence/de-takes/de.json.gz"
  # another agent's hook, fetching the same run, finishes first: the run's cache directory appears meanwhile
  if [ -n "${GH_DOWNLOAD_RACE:-}" ]; then
    final="${dir%.part*}"; mkdir -p "$final/convergence-diagnostics-de-convergence/de-takes"
    echo takes > "$final/convergence-diagnostics-de-convergence/de-takes/de.json.gz"
  fi
  exit 0
fi
workflow="" jqexpr="" sub="$1" apipath="${2:-}"
while [ $# -gt 0 ]; do
  case "$1" in --workflow) workflow="$2"; shift ;; --jq) jqexpr="$2"; shift ;; esac; shift
done
# `gh api repos/{owner}/{repo}/actions/runs/RUN --jq …`: one run, $STUB_RUN (JSON), through the hook's own filter;
# `…/runs/RUN/jobs…`: its jobs, $STUB_RUN_JOBS (JSON)
[ "$sub" = api ] && case "$apipath" in
  */jobs*) printf '%s' "${STUB_RUN_JOBS:-{\}}" | jq -r "$jqexpr"; exit ;;
  *) printf '%s' "${STUB_RUN:-{\}}" | jq -r "$jqexpr"; exit ;;
esac
case "$workflow" in
  Main) runs="${GH_MAIN:-[]}" ;; "Identity model convergence") runs="${GH_IMC:-[]}" ;; "Identity takes") runs="${GH_IT:-[]}" ;;
  "Verify scrape recording") runs="${GH_REC:-[]}" ;;
  *) echo "unknown workflow $workflow" >&2; exit 1 ;;
esac
printf '%s' "$runs" | jq -r "$jqexpr"
STUB
chmod +x "$ghstub/gh"
export PATH="$ghstub:$PATH"
trap 'rm -rf "$testroot"' EXIT

# THE RED GATE'S FIXTURE: the scratch repository the hook is pushed from, its commits and helpers, and the run JSON the
# stub answers with.
gate_setup() {
gate="$testroot/gate"; mkdir -p "$gate"
grepo="$gate/repo"; mkdir -p "$grepo"
scratch_repo "$grepo"
# touch <path>... and commit them with the given message lines; prints the new commit.
commit_paths() { # <message> [<trailer line>] -- <path>...
  local msg=() p
  while [ "$1" != -- ]; do msg+=(-m "$1"); shift; done; shift
  for p in "$@"; do mkdir -p "$grepo/$(dirname "$p")"; echo "$RANDOM" >> "$grepo/$p"; scratch_git "$grepo" add "$p"; done
  scratch_git "$grepo" commit -q "${msg[@]}"; scratch_git "$grepo" rev-parse HEAD; }
gbase="$(commit_paths base -- README web/src/main/scala/A.scala)"
fixing="$(commit_paths "a production fix" "Fixes-Red: 38520439037" -- web/src/main/scala/A.scala)"
plain="$(commit_paths "an undeclared production change" -- web/src/main/scala/A.scala)"
run_json() { # <run id> <status> <conclusion> <url tail> [<run number>]
  printf '{"databaseId":%s,"number":%s,"status":"%s","conclusion":"%s","url":"https://x/%s"}' "$1" "${5:-null}" "$2" "$3" "$1"; }
red="$(run_json 38520439037 completed failure 38520439037)"
green="$(run_json 38487614044 completed success 38487614044)"
cancelled="$(run_json 38470049143 completed cancelled 38470049143)"
running="$(run_json 38529260149 in_progress "" 38529260149)"
# Only the gate is under test here: the path checks the pushed paths select are skipped (the cases above cover them),
# driftguards too: the `fixing` commit's Fixes-Red: trailer selects it whatever the pushed paths; and the identity area,
# which a tools-only commit's worker/src/fixtures/ file selects (the capture readers, 2026-11-19).
pathchecks="judgements eslint drift driftguards snapshot dashboards metricalerts catalogue sbt identity scripttests actionlint shellcheck ios newchecks schedules estimates docrefs"
push() { # <range> -> exit code; stderr in $gate/err
  (cd "$grepo" && PREPUSH_SKIP="${PREPUSH_SKIP:-} $pathchecks" "$REPO_ROOT/scripts/hooks/pre-push" --range "$1" >/dev/null 2>"$gate/err"); echo $?; }
  all_green() { GH_MAIN="[$green]" GH_IMC="[$green]" GH_REC="[$green]" "$@"; }
}

# The repository as pre-push-gate-test.sh's cases leave it for the tools and reuse specs: a hooks directory and a foreign
# core.hooksPath, the script-test runner with --linux, the snapshot stamp's inputs check stubbed (the failing check the
# known-red cases ride: no JVM, a log of its own), sbt and java stubbed -- `fixture_base` that commit, and
# `snapshot_push` a push changing one path on it.
gate_fixture() {
  mkdir -p "$grepo/scripts/hooks"
  scratch_git "$grepo" config core.hooksPath "$gate/foreign-hooks"
printf '#!/usr/bin/env bash\necho "$*" >> "$STUB_RUNNER_ARGS"\ncase "$*" in *--linux*) [ -z "${STUB_NO_DOCKER:-}" ] || { echo "run-script-tests: --linux needs a running Docker" >&2; exit 2; }; exit "${STUB_LINUX_EXIT:-0}" ;; esac; exit 0\n' > "$grepo/scripts/run-script-tests"
  chmod +x "$grepo/scripts/run-script-tests"
  scratch_git "$grepo" add scripts/run-script-tests && scratch_git "$grepo" commit -qm "a runner with --linux"
printf '#!/usr/bin/env bash\necho ran >> "$STUB_SNAPSHOT_RAN"\necho "${STUB_SNAPSHOT_LINE:-FAIL: the snapshot inputs moved at c0ffee}" \nexit "${STUB_SNAPSHOT_EXIT:-0}"\n' \
  > "$grepo/scripts/read-model-snapshot-inputs.sh"
chmod +x "$grepo/scripts/read-model-snapshot-inputs.sh"
scratch_git "$grepo" add scripts && scratch_git "$grepo" commit -qm "the snapshot inputs check, stubbed"
# the sbt check wants an sbt and a java (CI's script-test container has neither): stubbed, for the tools spec's cases
mkdir -p "$gate/sbt"; printf '#!/bin/sh\nexit 1\n' > "$gate/sbt/sbt"; printf '#!/bin/sh\nexit 0\n' > "$gate/sbt/java"
chmod +x "$gate/sbt/sbt" "$gate/sbt/java"
  fixture_base="$(scratch_git "$grepo" rev-parse HEAD)"
}
snapshot_push() { # <path> [<env>...] -> exit code, then how often the snapshot check ran; stderr in $gate/err
  local path=$1 head; shift
  scratch_git "$grepo" reset -q --hard "$fixture_base"; head="$(commit_paths "change $path" -- "$path")"; rm -f "$gate/ran"
  (cd "$grepo" && all_green env PREPUSH_SKIP="${pathchecks/ snapshot / }" STUB_SNAPSHOT_RAN="$gate/ran" "$@" \
    "$REPO_ROOT/scripts/hooks/pre-push" --range "$fixture_base..$head" >/dev/null 2>"$gate/err"); echo "$? $(cat "$gate/ran" 2>/dev/null | wc -l | tr -d ' ')"; }
