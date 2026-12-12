#!/usr/bin/env bash
# shellcheck disable=SC2154 # the stubs' and the fixture's variables, set in pre-push-test-lib.sh
# pre-push: the known-red baseline, a check's tool missing (it blocks, with the fix) and a check making no progress.
# Run: bash scripts/hooks/pre-push-tools-test.sh (the shared harness: pre-push-test-lib.sh)
# script-test-reads: scripts/stall-watch scripts/stall_watch.py
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/pre-push-test-lib.sh"

gate_setup
gate_fixture
# ── THE KNOWN-RED BASELINE: a check failing only as it fails on plain main does not block ─────────────────────────
# 2026-10-27: every land failed on main's own breakage, the fix included. With PREPUSH_BASELINE_DIR (agentctl sets it),
# <dir>/<base sha> holds the hook's output of the same checks on the base; a failure the base shares is said, not held
# against the push. Fail-closed: no baseline for the base, every failure blocks.
printf '\033[36m▸\033[0m pre-push: the known-red baseline\n'
known="$gate/known"; mkdir -p "$known"
# the baseline of fixture_base: the hook's own output of a run whose snapshot check fails with the default line
{ echo "pre-push baseline $fixture_base"; snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 >/dev/null; cat "$gate/err"; } \
  > "$known/$fixture_base.out"
check "the baseline run itself failed the snapshot check" "1" "$(grep -c 'snapshot FAILED' "$known/$fixture_base.out")"
mv "$known/$fixture_base.out" "$known/$fixture_base"
check "a failure plain main shares is said, not blocking" "0 1 1 1" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 PREPUSH_BASELINE_DIR="$known") $(grep -c 'KNOWN RED: snapshot' "$gate/err") $(grep -c 'FAIL: the snapshot inputs moved at c0ffee' "$gate/err")"
# ...wherever the host's mktemp puts the hook's temp files (2026-10-31: GNU mktemp honours $TMPDIR, on a GitHub runner
# /home/runner/work/_temp/...; the check's `full log: <tmp>/<check>.log` line differed run to run and no Linux land's
# known red held, while macOS's mktemp, ignoring $TMPDIR, passed). A GNU-like mktemp and a $TMPDIR outside /tmp and
# /var/folders, so this case fails the same way on a Mac.
mkdir -p "$gate/gnumktemp"; realmktemp="$(command -v mktemp)"
printf '#!/bin/sh\n[ "$*" = -d ] && exec "%s" -d "${TMPDIR%%/}/tmp.XXXXXXXXXX"\nexec "%s" "$@"\n' "$realmktemp" "$realmktemp" \
  > "$gate/gnumktemp/mktemp"; chmod +x "$gate/gnumktemp/mktemp"
mkdir -p "${XDG_CACHE_HOME:-$HOME/.cache}"; hosttmp="$(mktemp -d "${XDG_CACHE_HOME:-$HOME/.cache}/kinowo-hook-tmpdir.XXXXXX")"
gnu=(PATH="$gate/gnumktemp:$gate/sbt:$PATH" TMPDIR="$hosttmp")
cp "$known/$fixture_base" "$gate/baseline.kept"
{ echo "pre-push baseline $fixture_base"; snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 "${gnu[@]}" >/dev/null; cat "$gate/err"; } \
  > "$known/x" && mv "$known/x" "$known/$fixture_base"
check "...its temp files under a \$TMPDIR the host's mktemp honours (GNU): the baseline names them there" "1" \
  "$(grep -c "full log: $hosttmp/tmp\." "$known/$fixture_base")"
check "...and the same failure, its temp paths differing, is still said, not blocking" "0 1 1" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 "${gnu[@]}" PREPUSH_BASELINE_DIR="$known") $(grep -c 'KNOWN RED: snapshot' "$gate/err")"
rm -rf "$hosttmp"; mv "$gate/baseline.kept" "$known/$fixture_base"
check "...a failure plain main does not share blocks" "1 1 0" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 STUB_SNAPSHOT_LINE="Error: a new break" PREPUSH_BASELINE_DIR="$known") $(grep -c 'KNOWN RED' "$gate/err")"
check "...a change fixing the baseline's failure passes" "0 1 0" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json PREPUSH_BASELINE_DIR="$known") $(grep -c 'KNOWN RED' "$gate/err")"
check "...no baseline for the base: every failure blocks, said" "1 1 1" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 PREPUSH_BASELINE_DIR="$known/none") $(grep -c 'no known-red baseline for base' "$gate/err")"
sed '1s/.*/pre-push baseline of something else/' "$known/$fixture_base" > "$known/x" && mv "$known/x" "$known/$fixture_base"
check "...a baseline file not naming the base: every failure blocks" "1 1 1" \
  "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1 PREPUSH_BASELINE_DIR="$known") $(grep -c 'does not start' "$gate/err")"
check "...and without PREPUSH_BASELINE_DIR, as ever" "1 1" "$(snapshot_push test/resources/fixtures/08-06-2026/A.json STUB_SNAPSHOT_EXIT=1)"
rm -rf "$known"

# ── A CHECK'S TOOL MISSING BLOCKS THE PUSH, WITH THE FIX: never a silent skip ───────────────────────────────────────
# 2026-10-21: an agent's push, sbt off its PATH, skipped the sbt check ("sbt not installed — SKIPPED") and landed
# unchecked. A local tool missing is fixed locally, so the push fails and says how (user, 2026-10-21); only an external
# service unreachable (the GitOps clone) stays a warning.
printf '\033[36m▸\033[0m pre-push: a missing tool blocks the push, with the fix\n'
# $PATH with <tool>... gone: a directory holding one is replaced by links to its other commands.
path_without() { # <tool>...
  local d f t hit out="" shim
  shim="$(mktemp -d "$gate/without.XXXXXX")"
  while IFS= read -r d; do
    [ -n "$d" ] || continue
    hit=0; for t in "$@"; do [ -x "$d/$t" ] && hit=1; done
    if [ $hit = 0 ]; then out="$out:$d"; continue; fi
    for f in "$d"/*; do
      t="${f##*/}"; case " $* " in *" $t "*) continue ;; esac
      [ -e "$shim/$t" ] || ln -s "$f" "$shim/$t"
    done
    case ":$out:" in *":$shim:"*) ;; *) out="$out:$shim" ;; esac
  done < <(printf '%s\n' "$PATH" | tr ':' '\n')
  printf '%s' "${out#:}"; }
# a push changing <path> with only <checks> run (every other path check and the red gate skipped) -> exit code; stderr in
# $gate/err
py_abs="$(command -v python3)"   # the hook is Python: a PATH without python3 is run through the interpreter by path
tool_push() { # <path> <checks> [<env>...]
  local path=$1 skip=" $pathchecks redgate " c head; shift
  for c in $1; do skip="${skip/ $c / }"; done; shift
  scratch_git "$grepo" reset -q --hard "$fixture_base"; head="$(commit_paths "change $path" -- "$path")"
  (cd "$grepo" && all_green env PREPUSH_SKIP="$skip" "$@" \
    "$py_abs" "$REPO_ROOT/scripts/hooks/pre-push" --range "$fixture_base..$head" >/dev/null 2>"$gate/err"); echo $?; }
nosbt="$(path_without sbt)"
check "sbt not on PATH: the sbt check BLOCKS the push" "1 1" "$(tool_push src/X.scala sbt PATH="$nosbt") $(grep -c 'sbt FAILED' "$gate/err")"
check "...saying how to put it there (sdkman's sbt and java, or its init line)" "1 1" \
  "$(grep -c 'sdkman/candidates/sbt/current/bin' "$gate/err") $(grep -c 'sdkman-init.sh' "$gate/err")"
check "...and never that it skipped" "0" "$(grep -c 'sbt SKIPPED\|sbt not installed\|— SKIPPED' "$gate/err")"
check "PREPUSH_RATCHETS_ONLY (the fast precheck): a push selecting no ratchet report runs no sbt, so a missing one blocks nothing" "0" \
  "$(tool_push src/X.scala sbt PATH="$nosbt" PREPUSH_RATCHETS_ONLY=1)"
check "PREPUSH_SKIP=sbt still skips it, said out loud" "0 1" \
  "$(tool_push src/X.scala "" PATH="$nosbt") $(grep -c 'sbt SKIPPED (PREPUSH_SKIP)' "$gate/err")"
mkdir -p "$gate/nojava"; printf '#!/bin/sh\necho "Unable to locate a Java Runtime." >&2\nexit 1\n' > "$gate/nojava/java"
chmod +x "$gate/nojava/java"
check "sbt there but no java that runs (macOS's /usr/bin/java stub): BLOCKED, with the fix" "1 1" \
  "$(tool_push src/X.scala sbt PATH="$gate/nojava:$gate/sbt:$PATH" JAVA_HOME=) $(grep -c 'java.*sdkman/candidates/java/current/bin' "$gate/err")"
# ── A NEW REPO-READING SPEC NEEDS ITS LINT-REGISTRY ROW, BEFORE IT LANDS ───────────────────────────────────────────
# deploy.IdentityTakesWiringSpec (Tool self-tests #158) and deploy.OrderCompareWiringSpec (#166) landed without a row:
# lint-registry-test.sh, the one check that saw it, runs only when a script changes, so each surfaced on main after the
# push. The sbt check, which every push of a spec runs, now refuses an unregistered one first (lint-registry-missing).
printf '\033[36m▸\033[0m pre-push: a new repo-reading spec needs its lint-registry row\n'
mkdir -p "$grepo/scripts/hooks"
printf 'worker:deploy.OtherWiringSpec\t@code\n' > "$grepo/scripts/hooks/lint-registry.tsv"
check "a push adding a deploy spec with no lint-registry row: the sbt check BLOCKS, naming it" "1 1" \
  "$(tool_push worker/src/test/scala/deploy/NewWiringSpec.scala sbt PATH="$gate/sbt:$PATH") $(grep -c 'worker:deploy.NewWiringSpec has no lint-registry row' "$gate/err")"
# ...in scalatest's failing-test shape (agentctl's hookoutput.FAIL_TEST), so a refused landing names the spec
check "...its line a failing test's: \`- <spec> ... *** FAILED ***\`" "1" \
  "$(grep -cE '(^|[[:space:]])-[[:space:]]+worker:deploy\.NewWiringSpec has no lint-registry row.* \*\*\* FAILED \*\*\*' "$gate/err")"
printf 'worker:deploy.NewWiringSpec\t@code\n' >> "$grepo/scripts/hooks/lint-registry.tsv"
check "...its row in place, nothing said of it" "0" \
  "$(tool_push worker/src/test/scala/deploy/NewWiringSpec.scala sbt PATH="$gate/sbt:$PATH" >/dev/null; grep -c 'has no lint-registry row' "$gate/err")"
# ...in any locale: both lists are sorted in C order, so `comm` must compare in it too. Under en_NZ.UTF-8 (the laptop's)
# a registry whose C order differs from the locale's made comm miss a row in place, and every push of a spec BLOCKED
# (pre-push-test.sh's scratch NodeCpuBudgetSpec, 2026-11-09).
printf 'Worker:zSpec\t@code\nworker:deploy.NewWiringSpec\t@code\n' > "$grepo/scripts/hooks/lint-registry.tsv"
check "...its row in place under a locale whose order is not C's, nothing said of it" "0" \
  "$(tool_push worker/src/test/scala/deploy/NewWiringSpec.scala sbt PATH="$gate/sbt:$PATH" LC_ALL=en_US.UTF-8 >/dev/null; grep -c 'has no lint-registry row' "$gate/err")"
# ...AND A ROW SELECTS ITS SPEC FOR EVERY PATH THE SPEC READS (Tool self-tests #194: ToolSelfTestsOffGateSpec's `@repo` row
# missed the two test/resources files it reads; lint-registry-test.sh saw it only on main). A push of a spec runs the
# reads check, scripts/ci/lint_registry_reads.py, in the sbt check too.
mkdir -p "$grepo/scripts/ci" "$grepo/data"
cp "$REPO_ROOT/scripts/hooks/pre-push" "$grepo/scripts/hooks/pre-push"
cp "$REPO_ROOT/scripts/hooks/lint-registry-missing" "$grepo/scripts/hooks/lint-registry-missing"
python3 "$REPO_ROOT/scripts/sandbox_copy.py" "$grepo" scripts/ci/lint_registry_reads.py > /dev/null  # with its import closure (the pool it sizes, its meter)
cp "$REPO_ROOT/scripts/hooks-path.sh" "$grepo/scripts/hooks-path.sh"; spec_copy_conventions "$grepo/scripts"; spec_copy_hook_files "$grepo/scripts"
echo rows > "$grepo/data/rows.tsv"
mkdir -p "$grepo/worker/src/test/scala/deploy"
printf 'class ReadsWiringSpec { val f = "data/rows.tsv" }\n' > "$grepo/worker/src/test/scala/deploy/ReadsWiringSpec.scala"
printf 'worker:deploy.NewWiringSpec\t@code\nworker:deploy.ReadsWiringSpec\t@code\n' > "$grepo/scripts/hooks/lint-registry.tsv"
check "a push of a spec whose row misses a path it reads: the sbt check BLOCKS, naming the spec and the path" "1 1" \
  "$(tool_push worker/src/test/scala/deploy/ReadsWiringSpec.scala sbt PATH="$gate/sbt:$PATH") $(grep -c 'worker:deploy.ReadsWiringSpec reads data/rows.tsv' "$gate/err")"
check "...its line a failing test's: \`- <spec> reads <path> ... *** FAILED ***\`" "1" \
  "$(grep -cE '(^|[[:space:]])-[[:space:]]+worker:deploy\.ReadsWiringSpec reads data/rows\.tsv.* \*\*\* FAILED \*\*\*' "$gate/err")"
printf 'worker:deploy.NewWiringSpec\t@code\nworker:deploy.ReadsWiringSpec\t@code data/*\n' > "$grepo/scripts/hooks/lint-registry.tsv"
check "...its row naming the path, nothing said of it" "0" \
  "$(tool_push worker/src/test/scala/deploy/ReadsWiringSpec.scala sbt PATH="$gate/sbt:$PATH" >/dev/null; grep -c 'ReadsWiringSpec reads' "$gate/err")"
rm -rf "$grepo/data" "$grepo/worker/src/test/scala/deploy/ReadsWiringSpec.scala"
rm -rf "$grepo/scripts"
check "shellcheck missing: the shellcheck check BLOCKS, with the fix" "1 1" \
  "$(tool_push x.sh shellcheck PATH="$(path_without shellcheck)") $(grep -c 'brew install shellcheck' "$gate/err")"
check "actionlint missing: a workflow push BLOCKS, with the fix" "1 1" \
  "$(tool_push .github/workflows/x.yml actionlint PATH="$(path_without actionlint)") $(grep -c 'brew install actionlint' "$gate/err")"
check "npm missing: the ESLint check BLOCKS, with the fix" "1 1" \
  "$(tool_push eslint.config.js eslint PATH="$(path_without npm)") $(grep -c 'npm not found' "$gate/err")"
# ...when asked for: actionlint runs after landing, on Main (the owner, 2026-12-03; pre_push_plan.AFTER_LANDING; ESLint came
# back before landing 2026-12-06), so a push that does not ask for it by name (PREPUSH_AFTER_LANDING) needs no actionlint
check "...not asked for (after landing, on Main): actionlint missing blocks nothing" "0 0" \
  "$(tool_push .github/workflows/x.yml actionlint PATH="$(path_without actionlint)" PREPUSH_AFTER_LANDING=) $(grep -c 'brew install actionlint' "$gate/err")"
# timezonefinder: Homebrew's python3 has none and refuses a pip install (PEP 668); 2026-11-17 an agent skipped the drift
# check for it. The check builds the pinned venv itself (scripts/timezonefinder-python) and blocks only when it cannot.
. "$REPO_ROOT/scripts/timezonefinder-python-stub.sh"; timezonefinder_python_stub "$gate/notzf"
mkdir -p "$grepo/scripts/ci"
printf '#!/bin/sh\ncommand -v python3 > "$STUB_DRIFT_PYTHON"\n' > "$grepo/scripts/ci/generated-artefacts-drift.sh"
chmod +x "$grepo/scripts/ci/generated-artefacts-drift.sh"
tzf=(PATH="$gate/notzf/bin:$PATH" KINOWO_TIMEZONEFINDER_VENVS="$gate/tzf-venvs" STUB_DRIFT_PYTHON="$gate/drift-python")
check "no timezonefinder and its venv cannot be built: the roster drift check BLOCKS, with the build's error and the fix" "1 1 1" \
  "$(tool_push data/pl/venues.json drift "${tzf[@]}" STUB_PIP_FAIL=1) $(grep -c 'No matching distribution' "$gate/err") $(grep -c 'Fix: scripts/timezonefinder-python' "$gate/err")"
check "no timezonefinder on PATH's python3: the check builds the pinned venv and runs the generators with its python3" "0 1" \
  "$(tool_push data/pl/venues.json drift "${tzf[@]}") $(case "$(cat "$gate/drift-python" 2>/dev/null)" in ("$gate/tzf-venvs/"*/bin/python3) echo 1 ;; (*) echo 0 ;; esac)"
rm -rf "$grepo/scripts" "$gate/tzf-venvs" "$gate/drift-python"
check "python3 missing: the dashboards check BLOCKS, with the fix" "1 1" \
  "$(tool_push infra/test/test_dashboards.py dashboards PATH="$(path_without python3)") $(grep -c 'python3 not found' "$gate/err")"
check "gh missing on a judgements push: BLOCKED (the served-takes check needs it), with the fix" "1 1" \
  "$(tool_push test/resources/fixtures/identity-judgements.tsv judgements PATH="$(path_without gh)") $(grep -c 'gh not found' "$gate/err")"
# NO STEP HANGS (2026-10-27: a land's hook sat 2.5 h in one sbt-warm call, the landing lock held): a check making no
# progress -- no CPU, no log, no sbt-warm progress mark -- for PREPUSH_STALL_SECONDS is ended, the hook failing with
# `pre-push STALLED: <check>` and exit 75, the stall signal agentctl land reads
# (only the check's own python3 hangs: the hook's other Python tools -- run-script-tests --reads -- run on the real one)
real_python3="$(command -v python3)"
mkdir -p "$gate/hungpy"; printf '#!/bin/sh\ncase "$1" in *test_dashboards.py) ;; *) exec %s "$@" ;; esac\necho $$ >> "$PY_HANGS"\nexec sleep 86400\n' "$real_python3" > "$gate/hungpy/python3"
chmod +x "$gate/hungpy/python3"; : > "$gate/py-hung"
scratch_git "$grepo" reset -q --hard "$fixture_base"; thung="$(commit_paths "change dashboards" -- infra/test/test_dashboards.py)"
code="$(cd "$grepo" && all_green spec_bounded env PREPUSH_SKIP="${pathchecks/dashboards/} redgate" PATH="$gate/hungpy:$PATH" \
  PY_HANGS="$gate/py-hung" PREPUSH_STALL_SECONDS=2 KINOWO_STALL_POLL_SECONDS=1 \
  "$REPO_ROOT/scripts/hooks/pre-push" --range "$fixture_base..$thung" >/dev/null 2>"$gate/err"; echo $?)"
check "a check making no progress is ended: exit 75, \`pre-push STALLED: <check>\`, no hung step left" "75 1 0" \
  "$code $(grep -c '^pre-push STALLED: dashboards' "$gate/err") $(spec_still_running "$gate/py-hung")"
# ...while one busy past the bound (CPU in its processes) is no stall, however loaded the machine: busy, it is runnable at
# every poll, whatever CPU share it gets (it loops in bash builtins, forking nothing)
printf '#!/usr/bin/env bash\ncase "$1" in *test_dashboards.py) ;; *) exec %s "$@" ;; esac\nend=$((SECONDS + 4)); while [ "$SECONDS" -lt "$end" ]; do :; done\n' "$real_python3" > "$gate/hungpy/python3"
code="$(cd "$grepo" && all_green spec_bounded env PREPUSH_SKIP="${pathchecks/dashboards/} redgate" PATH="$gate/hungpy:$PATH" \
  PREPUSH_STALL_SECONDS=2 KINOWO_STALL_POLL_SECONDS=1 KINOWO_STALL_CPU_CENTIS=10 \
  "$REPO_ROOT/scripts/hooks/pre-push" --range "$fixture_base..$thung" >/dev/null 2>"$gate/err"; echo $?)"
check "...while a check busy past the bound passes" "0 0" "$code $(grep -c 'STALLED' "$gate/err")"
# The red gate: its TOOLS missing block like any check's; GitHub itself unreachable blocks a production push too.
scratch_git "$grepo" reset -q --hard "$fixture_base"; tplain="$(commit_paths "a production change" -- web/src/main/scala/A.scala)"
gate_push() { (cd "$grepo" && PREPUSH_SKIP="$pathchecks" "$@" "$REPO_ROOT/scripts/hooks/pre-push" --range "$fixture_base..$tplain" \
  >/dev/null 2>"$gate/err"); echo $?; }
check "gh missing on a GitHub push: the red gate BLOCKS, with the fix" "1 1" \
  "$(gate_push env PATH="$(path_without gh)") $(grep -c 'brew install gh' "$gate/err")"
check "...GitHub unreachable: the gate unread, a production push is refused" "1 1" \
  "$(gate_push env GH_FAILS=1) $(grep -c 'red-build gate UNREAD' "$gate/err")"

# ── A DRY RUN ON A RED MAIN STILL RUNS EVERY CHECK, the red gate said last (2026-12-03: three lanes saw their sbt ratchets
# fail only in the landing queue, 1-2 h later, because `--range` stopped at the gate's refusal before any check ran) ──
printf '\033[36m▸\033[0m pre-push: a dry run on a red main\n'
scratch_git "$grepo" reset -q --hard "$fixture_base"
redhead="$(commit_paths "a production change and a snapshot input, no Fixes-Red" -- web/src/main/scala/A.scala test/resources/fixtures/08-06-2026/A.json)"
red_run() { # <hook args...> -- <env>... -> exit code, then how often the snapshot check ran; stderr in $gate/err
  local args=() ; while [ "$1" != -- ]; do args+=("$1"); shift; done; shift; rm -f "$gate/ran"
  (cd "$grepo" && env GH_MAIN="[$green]" GH_IMC="[$red]" GH_REC="[$green]" PREPUSH_SKIP="${pathchecks/ snapshot / }" \
    STUB_SNAPSHOT_RAN="$gate/ran" "$@" "$REPO_ROOT/scripts/hooks/pre-push" "${args[@]}" >/dev/null 2>"$gate/err"); echo "$? $(cat "$gate/ran" 2>/dev/null | wc -l | tr -d ' ')"; }
last_line_of() { tail -n 1 "$gate/err" | grep -c "$1"; }
line_of() { grep -n "$1" "$gate/err" | head -n 1 | cut -d: -f1; }
check "--range on a red main with a failing check: the check ran, both are said, exit 1" "1 1 1 1" \
  "$(red_run --range "$fixture_base..$redhead" -- STUB_SNAPSHOT_EXIT=1) $(grep -c 'snapshot FAILED' "$gate/err") $(grep -c 'RED GATE REFUSES this push; checks failed: snapshot' "$gate/err")"
check "...the red gate last, after the check's failure" "1 1" \
  "$(last_line_of 'RED GATE REFUSES') $([ "$(line_of 'snapshot FAILED')" -lt "$(line_of 'RED GATE REFUSES')" ] && echo 1 || echo 0)"
check "--range on a red main with clean checks: they ran, only the red gate is left, exit 1" "1 1 1 0 1" \
  "$(red_run --range "$fixture_base..$redhead" --) $(grep -c 'checks that ran are clear' "$gate/err") $(grep -c 'FAILED' "$gate/err") $(last_line_of 'RED GATE REFUSES')"
check "a real push to main on a red main is refused as ever: the gate stops it before any check" "1 0 0" \
  "$(cd "$grepo" && rm -f "$gate/ran"; printf 'refs/heads/main %s refs/heads/main %s\n' "$redhead" "$fixture_base" \
      | env GH_MAIN="[$green]" GH_IMC="[$red]" GH_REC="[$green]" PREPUSH_SKIP="${pathchecks/ snapshot / }" STUB_SNAPSHOT_RAN="$gate/ran" \
        STUB_SNAPSHOT_EXIT=1 "$REPO_ROOT/scripts/hooks/pre-push" origin url >/dev/null 2>"$gate/err"; echo $?) $(cat "$gate/ran" 2>/dev/null | wc -l | tr -d ' ') $(grep -c 'snapshot FAILED' "$gate/err")"
check "--range on a GREEN main: no red-gate line, a failing check fails as before" "1 0" \
  "$(red_run --range "$fixture_base..$redhead" -- STUB_SNAPSHOT_EXIT=1 GH_IMC="[$green]" | cut -d' ' -f1) $(grep -c 'RED GATE' "$gate/err")"

spec_summary
