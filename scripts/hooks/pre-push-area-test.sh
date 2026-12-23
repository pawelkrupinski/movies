#!/usr/bin/env bash
# shellcheck disable=SC2154 # the stubs' and the fixture's variables, set in pre-push-test-lib.sh
# script-test-selected-with: scripts/hooks/pre-push-test.sh (one spec split to run side by side: a change selecting either half runs both)
# pre-push's basic and area tests over a scratch repository with a recording sbt-warm, the identity drift check, an
# absolute core.hooksPath and --failure-summary. Split from pre-push-test.sh (2026-12-12): one file ran ~260 s, the long
# pole of a landing precheck's scripttests step and alone near its 300 s bound; the two halves run side by side.
# Run: bash scripts/hooks/pre-push-area-test.sh (the shared harness: pre-push-test-lib.sh)
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/pre-push-test-lib.sh"

# ── THE BASIC AND AREA TESTS RUN (scripts/hooks/local-tests.txt), AND NO LANDING CHECK IS ASKED FOR ───────────────
# The owner, 2026-10-26: no pre-merge CI. An identity change runs the identity set, a page change only the basic set
# (the page tests run on Main since 2026-11-17), a docs change neither (nor the basic set, which rides the sbt check); identity-landing-check's LANDABLE is required nowhere.
# A fake scripts/sbt-warm records each call; a fake sbt and java stand in for need_jvm.
printf '\033[36m▸\033[0m pre-push basic and area tests\n'
area="$testroot/area"; areabin="$testroot/areabin"; mkdir -p "$area/scripts/hooks" "$areabin"
scratch_repo "$area"
mkdir -p "$area/scripts/ci"
spec_copy_conventions "$area/scripts"; spec_copy_hook_files "$area/scripts"; for f in hooks/pre-push hooks/lint-registry-missing hooks-path.sh pure-move-check; do cp "$REPO_ROOT/scripts/$f" "$area/scripts/$f"; done
cp "$REPO_ROOT"/scripts/pure_move_*.py "$area/scripts/"
python3 "$REPO_ROOT/scripts/sandbox_copy.py" "$area" scripts/ci/identity_impact.py scripts/ci/shard_tests.py scripts/ci/population_walk_diff.py scripts/ci/commit_rules.py scripts/ci/trailers.py > /dev/null
mkdir -p "$area/scripts/lib"
echo '__pycache__/' > "$area/.gitignore"  # shard_tests now imports a module, whose bytecode the next `add -A` would commit as a scripts/ change
cp "$REPO_ROOT/scripts/lib/tool_git.py" "$REPO_ROOT/scripts/lib/tool_process.py" "$area/scripts/lib/"  # what the pure-move tools import
cat > "$area/scripts/hooks/local-tests.txt" <<'TESTS'
# a comment
basic sbt Test/compile
identity first [ -z "${FIRST_FAILS:-}" ] || { echo "SLICE ANSWERS MISSING: uk-halstead lacks 2 answer(s)"; exit 1; }; echo first-check >> "$AREA_CALLS"
identity sbt identity/test
identity sbt worker/testOnly services.identity.*
identity sh cat > /dev/null; echo stdin-reader >> "$AREA_CALLS"
identity sh echo area-sh-line >> "$AREA_CALLS"
TESTS
cat > "$area/scripts/sbt-warm" <<'STUB'
#!/usr/bin/env bash
printf 'sbt-warm' >> "$AREA_CALLS"; printf ' [%s]' "$@" >> "$AREA_CALLS"; echo >> "$AREA_CALLS"
case "$*" in *"${SBTWARM_FAILS:-no such}"*) echo "[error] Failed: Total 3, Failed 1"; exit 1 ;; esac
# the test-impact task: the classes $IMPACT_LINES names (unset: no answer, and the hook runs every identity test)
case "$1" in identityImpact\ *) [ -n "${IMPACT_LINES+x}" ] && printf '%b' "$IMPACT_LINES" > "${1##* }" ;; esac
# ...and its list of every test class, `<out>.tests` ($IMPACT_TESTS; unset: none written)
case "$1" in identityImpact\ *) [ -n "${IMPACT_TESTS+x}" ] && printf '%b' "$IMPACT_TESTS" > "${1##* }.tests" ;; esac
# the population walk's digest task: $WALK_DIGEST (unset: an empty answer, no rows kept)
case "$1" in identityWalkDigest\ *) printf '%s' "${WALK_DIGEST:-}" > "${1##* }" ;; esac
# the flip backlog check's walk (PopulationMonotonicitySpec.main): $SBTWARM_WALK printed, as sbt prints a runMain's lines
case "$1" in *"runMain services.identity.PopulationMonotonicitySpec "*) printf '%b' "${SBTWARM_WALK:-}" ;; esac
# the population walk's candidate (PopulationMonotonicitySpec): $SBTWARM_CANDIDATE written into the line's directory
for a in "$@"; do case "$a" in *-Didentity.population.candidates=*) [ -n "${SBTWARM_CANDIDATE:-}" ] && { d="${a##*-Didentity.population.candidates=}"
  d="${d%% *}"; mkdir -p "$d" && printf '%b' "$SBTWARM_CANDIDATE" > "$d/s.tsv"; } ;; esac; done
echo "[info] All tests passed."
STUB
# the base side (scripts/ci/population-walk-diff): its call recorded; $POPWALK_REFUSES refuses, naming a listing
cat > "$area/scripts/ci/population-walk-diff" <<'STUB'
#!/usr/bin/env bash
printf 'population-walk-diff [%s]\n' "$(ls "$1")" >> "$AREA_CALLS"
[ -z "${POPWALK_REFUSES:-}" ] || { echo "population walk: NEW flip the base does not have: $POPWALK_REFUSES"; exit 1; }
echo "population walk: 1 slice(s) judged against the base: nothing new"
STUB
chmod +x "$area/scripts/ci/population-walk-diff"
printf '#!/usr/bin/env bash\nprintf sbt >> "$AREA_CALLS"; printf " [%%s]" "$@" >> "$AREA_CALLS"; printf " {MONGODB_URI=%%s}" "${MONGODB_URI:-}" >> "$AREA_CALLS"; echo >> "$AREA_CALLS"\n[ -z "${PREPUSH_ONLY:-}${PREPUSH_ELSEWHERE:-}${PREPUSH_HEAVY_ROWS:-}${PREPUSH_HEAVY_MONGODB_URI:-}" ] || echo sbt-saw-the-split >> "$AREA_CALLS"\n' > "$areabin/sbt"
printf '#!/usr/bin/env bash\nexit 0\n' > "$areabin/java"
chmod +x "$area/scripts/sbt-warm" "$areabin/sbt" "$areabin/java"
scratch_git "$area" add -A; scratch_git "$area" commit -qm base
export AREA_CALLS="$testroot/area-calls"
area_push() { # <path> [env...]: commits <path> (message $AREA_MESSAGE, default "touches <path>"), runs the hook over that commit; prints the exit code
  local path="$1"; shift
  mkdir -p "$area/$(dirname "$path")"; echo "x $RANDOM" >> "$area/$path"
  scratch_git "$area" add -A; scratch_git "$area" commit -qm "${AREA_MESSAGE:-touches $path}"
  : > "$AREA_CALLS"
  (cd "$area" && env PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" "$@" \
     scripts/hooks/pre-push --range HEAD~1..HEAD > "$testroot/area-out" 2>&1); echo $?
}
calls() { grep -c -- "$1" "$AREA_CALLS"; }
basic_ran() { grep -cE '(\[|; )Test/compile(\]|;)' "$AREA_CALLS"; } # the basic line, in the sbt check's run (plain or warm)
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala)"
check "an identity change runs the identity set in one sbt-warm call, then its sh lines, and the basic set in the sbt check's run" "0 1 1 1 1" \
  "$code $(calls '\[identity/test\] \[worker/testOnly services.identity.\* -- -Didentity.population.candidates=[^]]*/population-walk\]') $(calls stdin-reader) $(calls area-sh-line) $(basic_ran)"
check "...identityImpact writing no answer said in one line, every identity test run: no traceback, here or in its logs" "1 0" \
  "$(grep -c 'no test-impact selection (sbt identityImpact wrote no answer) -- every identity test' "$testroot/area-out") $({ cat "$testroot/area-out"; find "$TMPDIR" -name '*.log' -exec cat {} +; } 2>/dev/null | grep -c Traceback)"
check "...the sh lines after the sbt lines" "area-sh-line" "$(grep -E '^area-sh-line$|\[identity/test\]' "$AREA_CALLS" | tail -1)"
check "...its first line before the area's sbt lines" "first-check" "$(grep -E '^first-check$|\[identity/test\]' "$AREA_CALLS" | head -1 | cut -c1-11)"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala FIRST_FAILS=1)"
check "a first line failing fails the area there, its output shown, no identity spec run" "1 1 0" \
  "$code $(grep -q 'SLICE ANSWERS MISSING: uk-halstead lacks 2 answer(s)' "$testroot/area-out" && echo 1) $(calls identity/test)"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala PREPUSH_IDENTITY_SHARD=2/3 IMPACT_LINES='identity services.identity.ResolverSpec\n')"
check "...and runs once: shard 1's, never another shard's" "0 0" "$code $(calls first-check)"
check "...and no longer asks whether identity-landing-check said LANDABLE" "0 0" \
  "$(grep -c 'LANDABLE' "$testroot/area-out") $(grep -c 'identity-landing-check' "$testroot/area-out")"
walk_digest=abababababababababababababababababababababababababababababababab
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala WALK_DIGEST=$walk_digest KINOWO_POPULATION_WALK_ROWS="$testroot/walk-rows")"
check "a walk digest keeps the population walk's rows under it: every identity line names the digest's directory" "0 1 1" \
  "$code $(calls "\\[worker/testOnly services.identity.\\* -- -Didentity.population.candidates=[^] ]*/population-walk -Didentity.population.cache=$testroot/walk-rows/$walk_digest\\]") $([ -d "$testroot/walk-rows/$walk_digest" ] && echo 1 || echo 0)"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala KINOWO_POPULATION_WALK_ROWS="$testroot/walk-rows")"
check "...and none without one: every slice walks" "0 0 1" \
  "$code $(calls 'population.cache=') $(grep -c 'no population walk digest' "$testroot/area-out")"
code="$(area_push web/src/main/assets/js/a.js)"
check "a page change runs the basic set only: the page tests run after landing, on Main (the owner, 2026-11-17)" \
  "0 1 0 0" "$code $(basic_ran) $(calls identity/test) $(calls area-sh-line)"
code="$(area_push docs/landing-process.md)"
check "a docs change runs neither area nor the basic set" "0 0" "$code $(wc -l < "$AREA_CALLS" | tr -d ' ')"
code="$(area_push worker/src/main/scala/services/movies/A.scala)"
check "a code change outside the areas runs the basic set only" "0 1 0" \
  "$code $(basic_ran) $(calls identity/test)"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala IMPACT_LINES='identity services.identity.ResolverSpec\nworker services.identity.AdapterSpec\nworker tools.OtherSpec\n')"
check "TEST-IMPACT SELECTION: the identity set narrowed to the classes the change reaches, each line's own" "0 1 0 0" \
  "$code $(calls '\[identity/testOnly services.identity.ResolverSpec -- -Didentity.population.candidates=[^]]*\] \[worker/testOnly services.identity.AdapterSpec -- -Didentity.population.candidates=[^]]*\]') $(calls '\[identity/test\]') $(calls OtherSpec)"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala IMPACT_LINES='ALL the build changed: build.sbt\n' IMPACT_TESTS='identity services.identity.ResolverSpec\nworker services.identity.AdapterSpec\nworker tools.OtherSpec\n')"
check "...and ALL runs every class once, by name: identity's specs not again under the worker's glob, the shards able to split it" "0 1 0" \
  "$code $(calls '\[identity/testOnly services.identity.ResolverSpec -- -Didentity.population.candidates=[^]]*\] \[worker/testOnly services.identity.AdapterSpec -- -Didentity.population.candidates=[^]]*\]') $(calls '\[identity/test\]')"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala IMPACT_LINES='web services.movies.ElsewhereSpec\n')"
check "...and none at all when it reaches no identity spec, said, nor its first line (a fixtures tool no spec reads)" "0 0 1 0" \
  "$code $(grep -cE '\[(identity|worker|web)/testOnly' "$AREA_CALLS") $(grep -c 'reaches no identity spec' "$testroot/area-out") $(calls first-check)"
check "...and no population walk against the base while no slice is a candidate" "0" "$(calls population-walk-diff)"
# FROM A CHECK TREE (scripts/identity-impact-check `hook` runs the real one): the identity selection in a detached
# worktree of the clone, its TMPDIR elsewhere, as a landing check's checkout is; PREPUSH_IDENTITY_PLAN writes the plan
# and runs nothing.
checktree="$testroot/checktree"; checktmp="$testroot/checktmp"; mkdir -p "$checktmp"
scratch_git "$area" worktree add -q --detach "$checktree" HEAD
cp "$area/scripts/sbt-warm" "$checktree/scripts/sbt-warm"
check_tree_plan() { # [env...]: the hook's identity plan for the area's last commit, from the check tree; prints its exit code
  : > "$AREA_CALLS"; rm -f "$testroot/plan"
  (cd "$checktree" && env PATH="$areabin:$PATH" TMPDIR="$checktmp" PREPUSH_SKIP="eslint jsquality lintspecs" PREPUSH_ONLY=identity \
     PREPUSH_IDENTITY_PLAN="$testroot/plan" "$@" scripts/hooks/pre-push --checks-only HEAD~1..HEAD > "$testroot/area-out" 2>&1)
  echo $?
}
code="$(check_tree_plan IMPACT_LINES='identity services.identity.ResolverSpec\n')"
check "PREPUSH_IDENTITY_PLAN from a check tree: the selection's plan written, its summary first, nothing run" "0 1 1 0 0" \
  "$code $(grep -c '^# the specs the change reaches (1 test classes in every module); countries in scope' "$testroot/plan") $(grep -cE '^identity/testOnly services.identity.ResolverSpec( |$)' "$testroot/plan") $(calls '/testOnly') $(calls first-check)"
code="$(check_tree_plan)"
check "...and no answer from identityImpact there: said, every identity line the plan, no traceback" "0 1 2 0" \
  "$code $(grep -c '^# no test-impact selection (sbt identityImpact wrote no answer) -- every identity test' "$testroot/plan") $(grep -vc '^#' "$testroot/plan") $({ cat "$testroot/area-out"; find "$checktmp" -name '*.log' -exec cat {} +; } 2>/dev/null | grep -c Traceback)"
scratch_git "$area" worktree remove --force "$checktree"
# --verify-only (agentctl's combined tree) through the checkout's KEPT server: the touched modules' unit tests narrowed by
# the same selection -- the worker's whole rest row cost a worker-touching verification ~70-90 s for the few specs the
# change reaches. A process standing in for the kept server (its cwd the checkout, `--detach-stdio` in its arguments).
cp "$REPO_ROOT/build.sbt" "$area/build.sbt"; scratch_git "$area" add build.sbt; scratch_git "$area" commit -qm "the build"
(cd "$area" && exec -a "xsbt.boot.Boot --detach-stdio" sleep 600) & kept_server=$!
verify_push() { # [env...]: a worker change verified as agentctl's combined tree; prints the exit code
  echo "x $RANDOM" >> "$area/worker/src/main/scala/services/movies/V.scala"
  scratch_git "$area" add -A; scratch_git "$area" commit -qm "touches the worker"
  : > "$AREA_CALLS"
  (cd "$area" && env PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" "$@" \
     scripts/hooks/pre-push --verify-only HEAD~1..HEAD > "$testroot/area-out" 2>&1); echo $?
}
code="$(verify_push IMPACT_LINES='worker modules.VSpec\nworker services.identity.ElsewhereSpec\nweb services.movies.WebSpec\n')"
check "--verify-only through the kept server: the worker's unit row narrowed to the classes the change reaches" "0 1 0 0" \
  "$code $(calls 'worker/testOnly modules.VSpec') $(calls 'worker/testOnly \* -services') $(calls 'ElsewhereSpec\|WebSpec')"
code="$(verify_push)"
check "...and with no selection, the whole rest row, said" "0 1 1" \
  "$code $(calls 'worker/testOnly \* -services.identity.\* -scripts.\* -tools.\*') $(grep -c 'no test-impact selection' "$testroot/area-out")"
# review round 7: with no selection naming the change's readers (ALL, none), the lints walking every module's sources
# -- what the READS lines add to a narrowed one -- were left out of an untouched module, where coverage should be widest
mkdir -p "$area/common/src/test/scala/tools"
printf 'class WalkerLintSpec { val trees = testsupport.ModuleSources.SourceTrees }\n' > "$area/common/src/test/scala/tools/WalkerLintSpec.scala"
scratch_git "$area" add common; scratch_git "$area" commit -qm "a walker, before the change: common untouched by it"
code="$(verify_push)"
check "...and every module's source-walking lints join it" "0 1" "$code $(calls 'common/testOnly tools.WalkerLintSpec')"
code="$(verify_push IMPACT_LINES='ALL the build changed: build.sbt\n')"
check "...as they do when the selection says ALL" "0 1" "$code $(calls 'common/testOnly tools.WalkerLintSpec')"
code="$(verify_push IMPACT_LINES='worker modules.VSpec\n')"
check "...but not when the selection names the readers (their READS lines)" "0 0" "$code $(calls WalkerLintSpec)"
scratch_git "$area" rm -q common/src/test/scala/tools/WalkerLintSpec.scala; scratch_git "$area" commit -qm "the walker, gone"
kill "$kept_server" 2> /dev/null; wait "$kept_server" 2> /dev/null
scratch_git "$area" rm -q build.sbt; scratch_git "$area" commit -qm "the build, gone"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala SBTWARM_CANDIDATE='slice\tdrift-slices/uk/x\n')"
check "THE POPULATION WALK: a candidate slice is judged against the base, and passes when it adds nothing" "0 1" \
  "$code $(calls 'population-walk-diff \[s.tsv\]')"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala SBTWARM_CANDIDATE='slice\tdrift-slices/uk/x\n' \
  POPWALK_REFUSES='drift-slices/uk/x: Lighthouse Poole | PFF: Hen [chain 3]')"
check "...and a flip the base lacks blocks the push, the listing named" "1 1 1" \
  "$code $(grep -c 'blocked by: identity' "$testroot/area-out") $(grep -c 'NEW flip the base does not have: drift-slices/uk/x: Lighthouse Poole' "$testroot/area-out")"
# THE FLIP BACKLOG IS COMPLETE (Main #2515): a slice committed without the population rows its walk finds refuses
grinch=test/resources/fixtures/drift-slices/de/grinch-05c3cfc6
backlog_before="$(cat "$area/test/resources/fixtures/identity-flip-backlog.tsv" 2> /dev/null || echo absent)"
grinch_walk='# drift-slices/de/grinch-05c3cfc6: 1 flip(s) in 3.1s\ndrift-slices/de/grinch-05c3cfc6\tBurgtheater Ratzeburg\tAdventskino: Der Grinch\tfilm-film-film: model tmdb:8871@30 -> tmdb:360920@35 -> tmdb:8871@39 [chain 3]\n'
code="$(area_push "$grinch/slice.json" SBTWARM_WALK="$grinch_walk")"
check "THE FLIP BACKLOG: a drift slice alone is walked, and a flip no population row names blocks the push with its row" "1 1 1 1" \
  "$code $(calls 'runMain services.identity.PopulationMonotonicitySpec test/resources/fixtures/drift-slices/de/grinch-05c3cfc6\]') $(grep -c 'blocked by: flipbacklog' "$testroot/area-out") $(grep -c "$(printf 'population\tde\t\tdrift-slices/de/grinch-05c3cfc6\tBurgtheater Ratzeburg')" "$testroot/area-out")"
# beside the identity area (which walks every slice), walked once between the two: one walk digest asked, the flip
# backlog's walk given the area's row cache, which the area's spec reads it back from
echo "y $RANDOM" >> "$area/identity/src/main/scala/services/identity/Resolver.scala"
code="$(area_push "$grinch/slice.json" SBTWARM_WALK="$grinch_walk" WALK_DIGEST=$walk_digest KINOWO_POPULATION_WALK_ROWS="$testroot/walk-rows")"
check "...walked once beside the identity area: one walk digest asked, the walk given the area's row cache" "1 1 1" \
  "$(calls '\[identityWalkDigest ') $(calls "runMain services.identity.PopulationMonotonicitySpec --cache $testroot/walk-rows/$walk_digest test/resources/fixtures/drift-slices/de/grinch-05c3cfc6\\]") $(calls "population.cache=$testroot/walk-rows/$walk_digest")"
printf 'kind\tcountry\tseed\tslice\tvenue\trawTitle\ttakes\tfirstSeen\towner\tnote\npopulation\tde\t\tdrift-slices/de/grinch-05c3cfc6\tBurgtheater Ratzeburg\tAdventskino: Der Grinch\t\t2026-11-16\tidentity\tfilm-film-film\n' \
  > "$area/test/resources/fixtures/identity-flip-backlog.tsv"
code="$(area_push "$grinch/slice.json" SBTWARM_WALK="$grinch_walk" PREPUSH_SKIP="eslint lintspecs sbt identity allowlists driftguards")"
check "...and passes once the slice comes with its rows" "0 1" \
  "$code $(calls 'runMain services.identity.PopulationMonotonicitySpec')"
code="$(area_push test/resources/fixtures/drift-gate-seeds.tsv)"
check "...and a change bringing no slice walks nothing" "0 0 1" \
  "$code $(calls runMain) $(grep -c 'flipbacklog: no slice the change brings' "$testroot/area-out")"
# the area as it was: the slice gone, the backlog's text back (the drift checks below edit it)
scratch_git "$area" rm -rq "$grinch"
if [ "$backlog_before" = absent ]; then scratch_git "$area" rm -q test/resources/fixtures/identity-flip-backlog.tsv
else printf '%s\n' "$backlog_before" > "$area/test/resources/fixtures/identity-flip-backlog.tsv"; scratch_git "$area" add -A; fi
scratch_git "$area" commit -qm "the flip backlog checks, undone"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala SBTWARM_FAILS=identity/test)"
check "a failing identity set blocks the push, naming the check and the failure" "1 1 1" \
  "$code $(grep -c 'blocked by: identity' "$testroot/area-out") $(grep -c 'Failed 1' "$testroot/area-out")"
code="$(area_push worker/src/main/scala/services/movies/H.scala PREPUSH_HEAVY_ROWS=1 PREPUSH_ONLY=itrest MONGODB_URI=mongodb://x)"
check "THE HEAVY ROWS: the landing check's itrest job runs Main's itAll command, nothing else" "0 1 0" \
  "$code $(calls '\[-batch\] \[itAll\]') $(basic_ran)"
code="$(area_push worker/src/main/scala/services/movies/H.scala PREPUSH_HEAVY_ROWS=1 PREPUSH_ONLY=itrest MONGODB_URI=)"
check "...and blocks, naming the fix, without a MongoDB to run it against" "1 1" \
  "$code $(grep -c 'no \$PREPUSH_HEAVY_MONGODB_URI' "$testroot/area-out")"
# the heavy rows ride the rest's job (2026-11-18): its MongoDB is named to them alone, never to the basic set's e2e specs
code="$(area_push worker/src/main/scala/services/movies/H.scala PREPUSH_HEAVY_ROWS=1 PREPUSH_HEAVY_MONGODB_URI=mongodb://heavy)"
# (a worker change runs both integration rows, rest and identity: two itAll calls, each with it)
check "...beside the sbt check, the heavy rows alone get the job's MongoDB" "0 1 2 0" \
  "$code $(basic_ran) $(calls '\[itAll\] {MONGODB_URI=mongodb://heavy}') $(grep -E '(\[|; )Test/compile(\]|;)' "$AREA_CALLS" | grep -c 'mongodb://heavy')"
check "...and no check the hook runs inherits the job's split (a self-test's own hook took the landing check's: run 44246845439)" "0" \
  "$(calls sbt-saw-the-split)"
mkdir -p "$area/infra/bin"
printf '#!/usr/bin/env bash\necho fetch-gitops >> "$AREA_CALLS"; mkdir -p "$KINOWO_GITOPS_DEST"\n' > "$area/infra/bin/fetch-gitops"
chmod +x "$area/infra/bin/fetch-gitops"; scratch_git "$area" add infra/bin/fetch-gitops; scratch_git "$area" commit -qm "a fake fetch-gitops"
code="$(area_push worker/src/main/scala/services/movies/H.scala PREPUSH_HEAVY_ROWS=1 PREPUSH_ONLY=itrest PREPUSH_HEAVY_MONGODB_URI=mongodb://heavy)"
check "...and itrest fetches the GitOps manifests its deploy specs read when none are in place" "0 1 1" \
  "$code $(calls '^fetch-gitops$') $(calls '\[itAll\]')"
rm -rf "$area/infra/kubernetes"; scratch_git "$area" rm -q infra/bin/fetch-gitops; scratch_git "$area" commit -qm "the fake fetch-gitops, gone"
# THE LINUX PASS (run-script-tests --linux, in Docker) only off Linux: on Linux (ci-runner's landing checks) the native
# run is the Linux run, and the Docker copy repeated it for 120-150 CPU-s a job (2026-11-18). A fake run-script-tests.
printf '#!/usr/bin/env bash\n# --linux --floor)\n[ "$1" = --reads ] && exit 0\necho "run-script-tests $*" >> "$AREA_CALLS"; echo "1 passed"\n' > "$area/scripts/run-script-tests"
chmod +x "$area/scripts/run-script-tests"; scratch_git "$area" add scripts/run-script-tests; scratch_git "$area" commit -qm "a fake run-script-tests"
code="$(area_push scripts/ci/s.sh PREPUSH_SKIP="eslint lintspecs floor shellcheck sbt" PREPUSH_UNAME=Linux)"
check "on Linux the script self-tests run natively, once: no Docker pass repeating them" "0 1 0 1" \
  "$code $(calls 'run-script-tests --changed') $(calls 'run-script-tests --linux') $(grep -c "on Linux: this run is Linux's" "$testroot/area-out")"
code="$(area_push scripts/ci/s.sh PREPUSH_SKIP="eslint lintspecs floor shellcheck sbt" PREPUSH_UNAME=Darwin)"
check "...on a Mac the Docker pass runs beside them, as CI's Linux" "0 1 1" \
  "$code $(calls 'run-script-tests --changed') $(calls 'run-script-tests --linux')"
scratch_git "$area" rm -q scripts/run-script-tests scripts/ci/s.sh; scratch_git "$area" commit -qm "the fake run-script-tests, gone"
code="$(area_push identity/src/main/scala/services/identity/S.scala PREPUSH_ELSEWHERE=identity)"
check "THE SPLIT CHECK: PREPUSH_ELSEWHERE=identity leaves the identity set to the other job, said, and runs the rest" "0 0 1 1" \
  "$code $(calls identity/test) $(basic_ran) $(grep -c "left to the landing check's other job(s): identity" "$testroot/area-out")"
code="$(area_push identity/src/main/scala/services/identity/S.scala PREPUSH_ONLY=identity)"
check "...and PREPUSH_ONLY=identity runs the identity set alone" "0 1 0" "$code $(calls '\[identity/test\]') $(basic_ran)"
code="$(area_push worker/src/main/scala/services/movies/B.scala PREPUSH_ONLY=identity)"
check "...which a push selecting no identity check passes with nothing run" "0 0" "$code $(wc -l < "$AREA_CALLS" | tr -d ' ')"
# THE LANDING CHECK'S PLAN: PREPUSH_LIST=1 prints the checks (the job's share of them), runs none
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala PREPUSH_LIST=1)"
check "PREPUSH_LIST=1 prints the selected checks and runs none" "0 driftguards nosync concepts sbt identity 0" \
  "$code $(grep -vE 'pre-push' "$testroot/area-out" | tr '\n' ' ' | sed 's/ $//') $(wc -l < "$AREA_CALLS" | tr -d ' ')"
# THE DRIFT GUARDS ON A RED FIX, WHATEVER ITS PATHS: CI's commit rules judge every pushed commit, and the slice rule reads
# the message (`Fixes-Red:` and drift/flips), not the paths: a scripts-only "drift explorer" fix the hook never judged
# turned Main #2172's commit rules red (cc12f1e4f, fc7a64ef3).
code="$(AREA_MESSAGE=$'Drift explorer: survive a failed run\n\nFixes-Red: 7' area_push scripts/ci/x.sh PREPUSH_LIST=1)"
check "a commit claiming a red fix selects the drift guards whatever paths it touches" "0 1" \
  "$code $(grep -cx driftguards "$testroot/area-out")"
code="$(area_push scripts/ci/y.sh PREPUSH_LIST=1)"
check "...and a push claiming none, off the drift paths, still does not" "0 0" "$code $(grep -cx driftguards "$testroot/area-out")"
code="$(area_push identity/src/main/scala/services/identity/Resolver.scala PREPUSH_LIST=1 PREPUSH_ONLY=identity)"
check "...with PREPUSH_ONLY, the job's own share" "0 identity" "$code $(grep -vE 'pre-push' "$testroot/area-out" | tr '\n' ' ' | sed 's/ $//')"
code="$(area_push worker/src/main/scala/services/movies/L.scala PREPUSH_LIST=1 PREPUSH_ONLY=identity)"
check "...and nothing for a change that selects none of it" "0 " "$code $(grep -vE 'pre-push' "$testroot/area-out" | tr '\n' ' ')"
# A PURE MOVE'S CLAIM HOLDS: `Pure-Move: verified` selects the check whatever the commit touches, and the commit must be one
code="$(AREA_MESSAGE=$'Notes: a line more\n\nPure-Move: verified' area_push notes/a.txt PREPUSH_LIST=1)"
check "a commit claiming a pure move selects the puremove check whatever it touches" "0 1" "$code $(grep -cx puremove "$testroot/area-out")"
code="$(AREA_MESSAGE=$'Notes: a line more\n\nPure-Move: verified' area_push notes/a.txt)"
check "...and a claim that is no move refuses the push, naming the check" "1 1" \
  "$code $(grep -c "puremove: .* says 'Pure-Move: verified' but scripts/pure-move-check does not find a pure move" "$testroot/area-out")"
mkdir -p "$area/notes/moved"; scratch_git "$area" mv notes/a.txt notes/moved/a.txt
scratch_git "$area" commit -qm $'Notes: moved\n\nPure-Move: verified'
code=0; (cd "$area" && env PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" scripts/hooks/pre-push --range HEAD~1..HEAD \
  > "$testroot/area-out" 2>&1) || code=$?
check "...and a real move passes it" "0 1" "$code $(grep -c 'puremove: .* is a pure move' "$testroot/area-out")"
code="$(area_push notes/b.txt PREPUSH_LIST=1)"
check "...and a commit with no claim does not select it" "0 0" "$code $(grep -cx puremove "$testroot/area-out")"
# A VERIFIED PURE MOVE OWES NO IDENTITY AREA (2026-11-19, "make it simpler and faster"): its identity paths select the
# puremove check, not the identity shards and heavy rows -- a pure move moves no take (identity-what-if skips one too);
# an identity path a commit WITHOUT the claim touches still selects them
list_range() { # <range> [env...]: the hook's PREPUSH_LIST over <range>, one line
  local range="$1"; shift
  (cd "$area" && env PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" PREPUSH_LIST=1 "$@" \
     scripts/hooks/pre-push --range "$range" 2>/dev/null) | tr '\n' ' ' | sed 's/ $//'
}
has_check() { case " $1 " in *" $2 "*) echo 1 ;; *) echo 0 ;; esac; }
AREA_MESSAGE=$'Resolver: moved\n\nPure-Move: verified' area_push identity/src/main/scala/services/identity/Moved.scala > /dev/null
listed="$(list_range HEAD~1..HEAD PREPUSH_HEAVY_ROWS=1)"
check "a verified pure move of an identity path selects puremove, not the identity area or its heavy rows" "1 0 0 1" \
  "$(has_check "$listed" puremove) $(has_check "$listed" identity) $(has_check "$listed" itidentity) $(has_check "$listed" sbt)"
area_push worker/src/main/scala/services/movies/After.scala > /dev/null
listed="$(list_range HEAD~2..HEAD)"
check "...beside an unclaimed commit off the identity paths, still none" "1 0" \
  "$(has_check "$listed" puremove) $(has_check "$listed" identity)"
area_push identity/src/main/scala/services/identity/Changed.scala > /dev/null
listed="$(list_range HEAD~3..HEAD PREPUSH_HEAVY_ROWS=1)"
check "...but an unclaimed commit on an identity path selects the area and its heavy rows" "1 1 1" \
  "$(has_check "$listed" puremove) $(has_check "$listed" identity) $(has_check "$listed" itidentity)"
AREA_MESSAGE=$'Resolver: moved\n\nPure-Move: maybe' area_push identity/src/main/scala/services/identity/Claimed.scala > /dev/null
listed="$(list_range HEAD~1..HEAD)"
check "...and so does a claim that is not 'verified'" "1" "$(has_check "$listed" identity)"
# THE IDENTITY SHARDS: PREPUSH_IDENTITY_SHARD=k/n runs shard k of the selected classes; the shards together run them all
shard_classes() { grep -o 'services\.identity\.[A-Za-z]*Spec' "$AREA_CALLS" | sort | tr '\n' ' '; }
all_in_shards=""
for k in 1 2 3; do
  code="$(area_push identity/src/main/scala/services/identity/Resolver.scala PREPUSH_ONLY=identity PREPUSH_IDENTITY_SHARD=$k/3 \
    IMPACT_LINES='identity services.identity.ASpec\nidentity services.identity.BSpec\nworker services.identity.CSpec\nworker services.identity.DSpec\n')"
  check "THE IDENTITY SHARDS: shard $k/3 passes, said" "0 1" "$code $(grep -c "identity: shard $k/3" "$testroot/area-out")"
  all_in_shards+="$(shard_classes)"
done
check "...and the three shards run every selected class exactly once" \
  "services.identity.ASpec services.identity.BSpec services.identity.CSpec services.identity.DSpec" \
  "$(printf '%s' "$all_in_shards" | tr ' ' '\n' | grep -v '^$' | sort | tr '\n' ' ' | sed 's/ $//')"

# ── THE IDENTITY DRIFT CHECK: a Fixes-Red push touching a drift path is judged on the red's drift rows, on CI ──────────────
# A fake scripts/identity-drift-ci notes its arguments; DRIFT_RC is its exit.
printf '\033[36m▸\033[0m pre-push identity drift check\n'
mkdir -p "$area/.github/actions/changed-paths"
cp "$REPO_ROOT/.github/actions/changed-paths/matches.sh" "$area/.github/actions/changed-paths/matches.sh"
cp "$REPO_ROOT/.github/identity-drift-paths.txt" "$area/.github/identity-drift-paths.txt"
cp "$REPO_ROOT/.github/identity-drift-gate-paths.txt" "$area/.github/identity-drift-gate-paths.txt"
cp "$REPO_ROOT/.github/allow-lists.txt" "$area/.github/allow-lists.txt"
mkdir -p "$area/scripts/ci" "$area/test/resources/fixtures"
printf '# reviewed flips\ncountry\tvenue\trawTitle\treason\n' > "$area/test/resources/fixtures/identity-flips-allow.tsv"
cat > "$area/scripts/identity-drift-ci" <<'STUB'
#!/usr/bin/env bash
echo "identity-drift-ci $*" >> "$AREA_CALLS"
echo "identity-drift-ci: run 99: 0/2 drift row(s) ended, run queued, 21 min" >&2
[ "${DRIFT_RC:-0}" = 1 ] && echo "DRIFT RED: takes-drift-2 (germany)"
exit "${DRIFT_RC:-0}"
STUB
chmod +x "$area/scripts/identity-drift-ci"
scratch_git "$area" add -A; scratch_git "$area" commit -qm "drift tooling"
drift_push() { # <path> <message> [env...]: commits <path> with <message>, runs the hook over it; prints the exit code
  local path="$1" message="$2"; shift 2
  mkdir -p "$area/$(dirname "$path")"; echo "x $RANDOM" >> "$area/$path"
  scratch_git "$area" add -A; scratch_git "$area" commit -qm "$message"
  : > "$AREA_CALLS"
  # GITHUB_ACTIONS unset: in a CI job (this test in agentctl's remote checks) the check is skipped, said -- tested below
  (cd "$area" && env -u GITHUB_ACTIONS PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" "$@" \
     scripts/hooks/pre-push --range HEAD~1..HEAD > "$testroot/area-out" 2>&1); echo $?
}
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a fix\n\nFixes-Red: 3726' GITHUB_ACTIONS=true)"
check "in a CI job the drift check dispatches nothing, and says main's run judges the fix" "0 0 1" \
  "$code $(calls identity-drift-ci) $(grep -c 'not run from a CI job' "$testroot/area-out")"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a fix\n\nFixes-Red: #2517; 3726')"
check "a Fixes-Red push touching a drift path runs the red's drift rows, each claimed run once, at the pushed commit" "0 1 1" \
  "$code $(calls "identity-drift-ci --head $(scratch_git "$area" rev-parse HEAD) --for-red 2517") $(calls 'for-red 3726')"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a fix\n\nFixes-Red: 3726' DRIFT_RC=1)"
check "...a red drift row refuses the push, naming the check" "1 1" "$code $(grep -c 'blocked by: identitydrift' "$testroot/area-out")"
# #1041's land: the drift rows sat queued on a saturated ci-runner, the hook printed nothing for 20 minutes, and agentctl
# ended it as a stalled check -- each poll's progress line is shown as it comes
check "...and shows the run's progress while it waits" "1" "$(grep -c 'identity-drift-ci: run 99: 0/2 drift row(s) ended' "$testroot/area-out")"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a fix\n\nFixes-Red: 3726' DRIFT_RC=2)"
check "...a run that could not be made warns and passes" "0 1" "$code $(grep -c 'no verdict for Fixes-Red: 3726' "$testroot/area-out")"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a speed-up\n\nFixes-Red: 3726\nRed-Unrelated: CI speed-up')"
check "a Red-Unrelated commit claims no fix: no drift run" "0 0" "$code $(calls identity-drift-ci)"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala 'no claim')"
check "a push claiming no red runs no drift check" "0 0" "$code $(calls identity-drift-ci)"
code="$(drift_push docs/fix.md $'a doc\n\nFixes-Red: 3726')"
check "a Fixes-Red push touching no drift path runs none" "0 0" "$code $(calls identity-drift-ci)"
# A CHECK'S BIRTH LANDS GREEN: the gate's own files, or New-Check:, run every drift row against main's
code="$(drift_push worker/src/test/scala/scripts/IdentityDrift.scala $'the harness, tightened\n\nDrift-Harness-Refactor: the drift guards\' self-test rule is commit_rules_test.py\'s')"
check "a push touching the gate itself runs every drift row against main's newest run" "0 1" \
  "$code $(calls "identity-drift-ci --head $(scratch_git "$area" rev-parse HEAD) --against main$")"
code="$(drift_push test/resources/fixtures/drift-gate-seeds.tsv 'the gate seeds, edited alone')"
check "...and so does a push touching only a gate file on no drift path (the gate seeds)" "0 1" \
  "$code $(calls 'against main$')"
# 2026-11-16 (Main #2515): a red fix adding four known-flip rows to the backlog dispatched every drift row and waited 75
# min on the starved measure queue. The differential drift gate decides nothing by the backlog (it labels pre-existing
# flips; scripts/ci/identity-drift-check.sh passes no --flips-baseline), so a backlog-only push is no check's birth.
code="$(drift_push test/resources/fixtures/identity-flip-backlog.tsv $'the backlog, edited alone\n\nFixes-Red: 3726')"
check "...but a push touching only the flip backlog, even one claiming a red, runs no drift row" "0 0" \
  "$code $(calls identity-drift-ci)"
scratch_git "$area" rm -q test/resources/fixtures/drift-gate-seeds.tsv; scratch_git "$area" commit -qm "the gate seeds, deleted"
: > "$AREA_CALLS"
code="$(cd "$area" && env -u GITHUB_ACTIONS PATH="$areabin:$PATH" PREPUSH_SKIP="eslint jsquality lintspecs" scripts/hooks/pre-push --range HEAD~1..HEAD > "$testroot/area-out" 2>&1; echo $?)"
check "...and so does one deleting it -- a deletion-only push runs that check alone" "0 1 0" \
  "$code $(calls 'against main$') $(grep -c 'fatal\|FAILED' "$testroot/area-out")"
code="$(drift_push identity/src/main/scala/services/identity/Resolver.scala $'a new check\n\nNew-Check: settled takes')"
check "...and so does a New-Check: push touching a drift path" "0 1" "$code $(calls 'against main')"
code="$(drift_push worker/src/test/scala/scripts/IdentityDrift.scala 'the harness, tightened' DRIFT_RC=1)"
check "...a row worse than main's refuses it, saying how a check lands green" "1 1" \
  "$code $(grep -c 'a new or tightened check lands green' "$testroot/area-out")"
# THE RATCHET: an allow-list row lands only with its check's birth
code="$(drift_push docs/x.md 'docs')"
printf 'de\t*\tCAMOUFLAGE\tlooks intended\n' >> "$area/test/resources/fixtures/identity-flips-allow.tsv"
scratch_git "$area" commit -qam "list a flip"
: > "$AREA_CALLS"
code="$(cd "$area" && env PATH="$areabin:$PATH" PREPUSH_SKIP="eslint lintspecs identitydrift" scripts/hooks/pre-push --range HEAD~1..HEAD > "$testroot/area-out" 2>&1; echo $?)"
check "a row added to a registered allow-list outside a check's birth is refused" "1 1 1" \
  "$code $(grep -c 'blocked by: allowlists' "$testroot/area-out") $(grep -c 'an allow-list only shrinks' "$testroot/area-out")"
unset AREA_CALLS

# ── AN ABSOLUTE core.hooksPath STILL RUNS THE PUSHING WORKTREE'S OWN HOOK ──────────────────────────
# core.hooksPath=scripts/hooks is relative, so each worktree runs its own checkout's hook. Something (very likely an
# IDE's git integration) rewrote it to the ROOT checkout's absolute path three times on 2026-10-14, and every worktree's
# push then ran the root checkout's OLD hook. The hook hands itself over to the pushing worktree's copy.
printf '\033[36m▸\033[0m pre-push under an absolute core.hooksPath\n'
hp="$testroot/hp"; mkdir -p "$hp"
scratch_repo "$hp/origin.git" --bare
scratch_repo "$hp/clone"
mkdir -p "$hp/clone/scripts/hooks"
# stamp <copy> <word>: the hook with a line where it goes on to run (not where it hands over; or in its plan-mode branch), recording which copy went on to run
stamp() { awk -v w="$2" -v m="$hp/ran" \
    '/^        machine.replace\(python_run\(hook, args\)\)/ { print "        open(\"" m "\", \"a\").write(\"" w "\\n\")" }
     /^        machine.replace\(decision.argv/ { print "        if not decision.exports:\n            open(\"" m "\", \"a\").write(\"" w "\\n\")" }
     { print }' \
  "$REPO_ROOT/scripts/hooks/pre-push" > "$1"; chmod +x "$1"; cp "$REPO_ROOT/scripts/hooks-path.sh" "$REPO_ROOT/scripts/root-checkout-check" "$(dirname "$1")/../"; spec_copy_conventions "$(dirname "$1")/.."; spec_copy_hook_files "$(dirname "$1")/.."; }
stamp "$hp/clone/scripts/hooks/pre-push" old
echo base > "$hp/clone/README"; scratch_git "$hp/clone" add -A; scratch_git "$hp/clone" commit -qm base
scratch_git "$hp/clone" remote add origin "$hp/origin.git"; scratch_git "$hp/clone" push -q origin HEAD:main 2>/dev/null
scratch_git "$hp/clone" fetch -q origin
scratch_git "$hp/clone" worktree add -q -b feature "$hp/wt" origin/main
stamp "$hp/wt/scripts/hooks/pre-push" new
echo doc > "$hp/wt/doc.md"; scratch_git "$hp/wt" add -A; scratch_git "$hp/wt" commit -qm "a newer hook"
scratch_git "$hp/clone" config core.hooksPath "$hp/clone/scripts/hooks"
rm -f "$hp/ran"
out="$(scratch_git "$hp/wt" push origin HEAD:refs/heads/feature 2>&1)"
check "an absolute hooksPath at the root's OLD hook still runs the pushing worktree's own" "new" "$(cat "$hp/ran" 2>/dev/null | tr '\n' ' ' | sed 's/ $//')"
check "...and warns that the hooks path is absolute" "1" "$(printf '%s\n' "$out" | grep -c 'core.hooksPath is absolute')"
rm -f "$hp/ran"
scratch_git "$hp/clone" config core.hooksPath scripts/hooks
echo more >> "$hp/wt/doc.md"; scratch_git "$hp/wt" commit -qam more
out="$(scratch_git "$hp/wt" push origin HEAD:refs/heads/feature 2>&1)"
check "the relative hooksPath runs the worktree's own hook once, no hand-over and no warning" "new 0" \
  "$(cat "$hp/ran" 2>/dev/null | tr '\n' ' ' | sed 's/ $//') $(printf '%s\n' "$out" | grep -c 'core.hooksPath is absolute')"
# the shared root checkout left detached: every push says so, and none is blocked for it
scratch_git "$hp/clone" checkout -q --detach
rm -f "$hp/ran"
echo detached >> "$hp/wt/doc.md"; scratch_git "$hp/wt" commit -qam detached
# the checks this scratch clone cannot run (no run-script-tests, no sbt) skipped: what is left is the warning's verdict
out="$(PREPUSH_SKIP="scripttests shellcheck sbt newchecks pyquality" scratch_git "$hp/wt" push origin HEAD:refs/heads/feature 2>&1)"; code=$?
check "a detached root checkout is warned about on a push from a worktree" "1" \
  "$(printf '%s\n' "$out" | grep -c "WARNING: the root checkout .* is on a DETACHED HEAD.*Fix: .* checkout main")"
check "...and the push still lands" "0 new" "$code $(cat "$hp/ran" 2>/dev/null | tr '\n' ' ' | sed 's/ $//')"
scratch_git "$hp/clone" checkout -q main
# a worktree whose hook is the very file the path names, or one handed over already, never hands over again
rm -f "$hp/ran"
scratch_git "$hp/clone" config core.hooksPath "$hp/clone/scripts/hooks"
echo again >> "$hp/wt/doc.md"; scratch_git "$hp/wt" commit -qam again
out="$(PREPUSH_DELEGATED_FROM=/elsewhere scratch_git "$hp/wt" push origin HEAD:refs/heads/feature 2>&1)"
check "a hook already handed over to runs itself (no recursion)" "old" "$(cat "$hp/ran" 2>/dev/null | tr '\n' ' ' | sed 's/ $//')"
# a dry-run mode names the file it means: every plan query runs the copy it was asked of, from whatever checkout
# (--lint-plan was missing from the list and handed over to the cwd's copy: lint_registry_reads.py asks its own)
for mode in --plan --compile-plan --unit-plan --lint-plan --script-test-plan; do
  rm -f "$hp/ran"
  (cd "$hp/wt" && "$hp/clone/scripts/hooks/pre-push" "$mode" < /dev/null > /dev/null 2>&1)
  check "a $mode query from another checkout runs the copy asked of, never hands over" "old" \
    "$(cat "$hp/ran" 2>/dev/null | tr '\n' ' ' | sed 's/ $//')"
done
# install-hooks.sh puts the relative path back: an absolute path to THIS checkout's scripts/hooks is the same directory,
# never "hooks that would stop running"; another directory holding hooks still is
mkdir -p "$hp/wt/scripts"; cp "$REPO_ROOT/scripts/install-hooks.sh" "$hp/wt/scripts/install-hooks.sh"; cp "$REPO_ROOT/scripts/hooks-path.sh" "$hp/wt/scripts/hooks-path.sh"
scratch_git "$hp/clone" config core.hooksPath "$hp/wt/scripts/hooks"
out="$(cd "$hp/wt" && bash scripts/install-hooks.sh 2>&1)"; code=$?
check "install-hooks rewrites an absolute path to this checkout's own scripts/hooks to the relative one" "0 scripts/hooks" \
  "$code $(scratch_git "$hp/clone" config --get core.hooksPath)"
scratch_git "$hp/clone" config core.hooksPath "$hp/clone/scripts/hooks"
(cd "$hp/wt" && bash scripts/install-hooks.sh >/dev/null 2>&1); code=$?
check "...and so is one to another worktree's scripts/hooks of this clone (what the IDE wrote)" "0 scripts/hooks" \
  "$code $(scratch_git "$hp/clone" config --get core.hooksPath)"
mkdir -p "$hp/foreign"; printf '#!/bin/sh\n' > "$hp/foreign/pre-commit"; chmod +x "$hp/foreign/pre-commit"
scratch_git "$hp/clone" config core.hooksPath "$hp/foreign"
(cd "$hp/wt" && bash scripts/install-hooks.sh >/dev/null 2>&1); code=$?
check "...but a foreign directory's hooks, which would stop running, are still refused" "1 $hp/foreign" \
  "$code $(scratch_git "$hp/clone" config --get core.hooksPath)"
rm -rf "$hp"

printf '\033[36m▸\033[0m pre-push --failure-summary\n'
# A failed sbt run's summary names its failures however many passing tests came before them: land 4ae7f84e4c's showed
# 60 passing `- should ...` lines and no failing test (2026-11-08).
fs_log="$testroot/sbt-failed.log"
{ for i in $(seq 1 120); do echo "[info] - should pass case $i"; done
  echo "[info] - should build scratch repositories through the helper *** FAILED ***"
  echo "[info]   1 direct git calls in tests: scripts/x-test.sh:46"
  for i in $(seq 1 30); do echo "[info] - should pass later case $i"; done
  echo "[info] *** 1 TEST FAILED ***"
  echo "[error] Failed tests:"
  echo "[error] 	deploy.SharedMachineStateLintSpec"
  echo "[error] (worker / Test / testOnly) sbt.TestsFailedException: Tests unsuccessful"; } > "$fs_log"
fs_out="$("$REPO_ROOT/scripts/hooks/pre-push" --failure-summary "$fs_log" < /dev/null 2>&1)"
check "the summary shows the failing test after 120 passing ones" 1 "$(grep -c 'helper \*\*\* FAILED' <<< "$fs_out")"
check "...with its message" 1 "$(grep -c 'direct git calls' <<< "$fs_out")"
check "...and sbt's failing spec and task" 2 "$(grep -cE 'SharedMachineStateLintSpec|TestsFailedException' <<< "$fs_out")"
check "...and no passing test's name" 0 "$(grep -c 'should pass' <<< "$fs_out")"
# A run that failed before any test or [error] line (sbt-warm refused, a JVM that never started) still says why.
printf 'sbt-warm: started the server\nsbt-warm: the server did not answer within 600 s\n' > "$fs_log"
fs_out="$("$REPO_ROOT/scripts/hooks/pre-push" --failure-summary "$fs_log" < /dev/null 2>&1)"
check "a failure with no test or [error] line shows the log's end" 1 "$(grep -c 'did not answer within' <<< "$fs_out")"

spec_summary
