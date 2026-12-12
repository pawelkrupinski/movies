#!/usr/bin/env bash
# shellcheck disable=SC2154 # the stubs' and the fixture's variables, set in pre-push-test-lib.sh
# pre-push's path selection: which checks a push's changed paths run, and that an unrelated push
# runs none of them. Run: bash scripts/hooks/pre-push-test.sh
# (one of four, run side by side: pre-push-test-lib.sh holds the shared harness and names the others)
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/pre-push-test-lib.sh"

printf '\033[36m▸\033[0m pre-push --plan\n'

# a spec of this family run by hand, or by a caller that did not set the variable, still writes no __pycache__ into the checkout
check "the specs' shared harness stops Python writing bytecode, whatever environment it is sourced in" "True" \
  "$(env -u PYTHONDONTWRITEBYTECODE bash -c '. "$1/scripts/hooks/pre-push-test-lib.sh" > /dev/null 2>&1; python3 -c "import sys; print(sys.dont_write_bytecode)"' _ "$REPO_ROOT")"

# plan <path>... -> the selected checks, space-separated
# (less `docrefs`, which any path a living doc names selects: its cases use plan_all, pre_push_test.py holds the rule itself)
plan_all() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --plan | tr '\n' ' ' | sed 's/ $//'; }
plan() { plan_all "$@" | tr ' ' '\n' | { grep -vx docrefs || true; } | tr '\n' ' ' | sed 's/ $//'; }

check "production JS runs ESLint, the JS/TS quality ratchet and the sbt check (no page area: the page tests run on Main, 2026-11-17)" "eslint jsquality sbt" "$(plan web/src/main/assets/js/shared/city.js)"
check "a page spec's JS runs ESLint and the sbt check" "eslint sbt" "$(plan web/src/page/resources/landing/hold-picker-panes.js)"
check "the ESLint config runs ESLint" "eslint" "$(plan eslint.config.js)"
# agentctl (~/bin lib/agentctl/queuesubmit.py land_refs_supported) reads land/ ref support off this file's text at main
check "the hook names refs/heads/land/, where agentctl reads that a land/ ref push checks nothing" "1" \
  "$(grep -c 'refs/heads/land/' "$REPO_ROOT/scripts/hooks/pre-push")"
# ...and off scripts/hooks/pre-push-capabilities (its reading of the file; the literal above its fallback)
check "the capabilities file lists land-refs, one capability a line" "1" \
  "$(grep -cx 'land-refs' "$REPO_ROOT/scripts/hooks/pre-push-capabilities")"
check "a repo-local ESLint rule runs ESLint" "eslint" "$(plan eslint-rules/storage-access-in-try.js)"
check "a version-dashboard source runs the JS/TS quality ratchet" "jsquality" "$(plan infra/version-dashboard/src/server.ts)"
check "...and so do its baseline and the measure" "jsquality" "$(plan test/resources/js-quality-baseline.tsv)"
check "a Python self-test selects no Python quality ratchet: it is reported, never held" "" "$(plan scripts/ci/x_test.py | tr ' ' '\n' | grep -x pyquality)"
check "a Python tool runs the Python quality ratchet" "pyquality" "$(plan scripts/ci/order_compare.py | tr ' ' '\n' | grep -x pyquality)"
check "...and so do its baseline, the measure and the pyright config" "pyquality|pyquality|pyquality" \
  "$(plan test/resources/py-quality-baseline.tsv)|$(plan scripts/py-quality/clones.py | tr ' ' '\n' | grep -x pyquality)|$(plan pyrightconfig.json)"
check "...an extension-less tool by its python shebang, a bash one never" "pyquality|" \
  "$(plan scripts/agent-procs | tr ' ' '\n' | grep -x pyquality)|$(plan scripts/ci-status | tr ' ' '\n' | grep -x pyquality)"
check "a version-dashboard test is reported, not gated: no check" "" "$(plan infra/version-dashboard/test/mobile/view.test.ts)"
check "a page spec's JS is not gated by the JS/TS quality ratchet" "eslint sbt" "$(plan web/src/page/resources/listing/grid.js)"
check "--js-quality-plan keeps the production JS/TS alone" "web/src/main/assets/js/i18n.js infra/version-dashboard/src/shared/exec.ts" \
  "$(printf '%s\n' web/src/main/assets/js/i18n.js page-tests-playwright/tests/a.spec.ts infra/version-dashboard/src/shared/exec.ts \
     infra/version-dashboard/test/a.test.ts | "$REPO_ROOT/scripts/hooks/pre-push" --js-quality-plan | tr '\n' ' ' | sed 's/ $//')"
# ...and the sbt check: CinemaRosterAuditSpec reads data/pl/venues.json (its lint-registry row names the file)
check "a roster source runs the generated-artefact drift check, the roster generators' self-tests, and its reader spec" "drift scripttests sbt" "$(plan data/pl/venues.json)"
check "a model file runs the drift check AND the sbt lints, and the identity area (narrowed to the specs reading it)" "nosync drift sbt identity" "$(plan common/src/main/scala/models/Cinema.scala)"
check "a generated geodata table runs the drift check AND the sbt lints" "nosync drift sbt" "$(plan geodata/src/main/scala/models/VenueTowns.scala)"
check "...and so does a generated table resource" "drift sbt" "$(plan geodata/src/main/resources/generated/venue-towns.tsv)"
check "the iOS City list runs the Swift ratchet, the drift check and the iOS compile" "mobilequality drift ios" "$(plan ios/Kinowo/Models/City.swift)"
check "a recorded fixture runs the snapshot stamp check" "snapshot" \
  "$(plan test/resources/fixtures/08-06-2026/www.bilety24.pl/kino/organizator/x)"
check "any Scala source runs the sbt lints" "nosync sbt" "$(plan web/src/main/scala/controllers/Foo.scala)"
# what a repo-reading self-test declares it reads (run-script-tests' READS) runs the self-tests, which select it: a spec
# for lint-registry-test.sh, a .py anywhere for python_floor_lint_test.py, a workflow for the workflow lints (#259-263)
check "a Scala spec runs the self-tests reading every spec, and the sbt lints" "nosync scripttests sbt" "$(plan web/src/test/scala/tools/FooSpec.scala)"
check "a Python file outside the script roots runs the self-tests reading every .py" "catalogue scripttests" "$(plan tools/devpanel/x.py)"
check "an alerting rule file runs the dashboard tests and the metric-alert lint" "dashboards metricalerts" \
  "$(plan infra/nix/files/monitoring/rules/k3s.rules)"
check "the metric catalogue (a new registration) runs the metric-alert lint" "metricalerts" \
  "$(plan infra/test/app-metrics-catalogue/worker.json)"
check "...and so does its exemptions file" "metricalerts" "$(plan test/resources/metrics-without-alerts.tsv)"
check "a metrics source runs the metric-alert lint and the sbt lints" "nosync metricalerts sbt" \
  "$(plan web/src/main/scala/services/metrics/web/WebCacheMetrics.scala)"
check "a Grafana dashboard runs the dashboard tests and the metric-coverage lint" "dashboards sbt" \
  "$(plan infra/nix/files/monitoring/grafana/dashboards/apps/kinowo-http.json)"
check "a workflow runs the gating-checks registry lint, the schedules check, the workflow lints' self-tests, actionlint, and the silenced-read lint" "newchecks schedules shellgate catalogue scripttests actionlint sbt" "$(plan .github/workflows/ci.yml)"
check "the external scheduler's generated schedule runs the schedules check" "schedules" "$(plan infra/nix/files/scheduled-workflows.json)"
check "a composite action runs the shell gate, actionlint (its run blocks' shellcheck), the self-tests, and the lint specs" "shellgate catalogue scripttests actionlint sbt" \
  "$(plan .github/actions/convergence-setup/action.yml)"
check "the local-tests list selects shellcheck by its directory (which skips it) and the lint specs" "scripttests shellcheck sbt" "$(plan scripts/hooks/local-tests.txt)"
check "a shell script runs the shell gate, its self-tests, shellcheck, and the lint specs" "shellgate catalogue scripttests shellcheck sbt" "$(plan scripts/ci/order-seed.sh)"
# a tool with no extension is shellchecked by its shell shebang: 50 under scripts/ (sbt-warm, gitops-specs, ...) never
# were, and sbt-warm's new SC2046 (d56231908, 2026-11-17) landed unseen
check "a bash tool with no extension runs shellcheck too" "shellgate catalogue scripttests shellcheck sbt" "$(plan scripts/gov-run)"
check "...but not a Python tool with no extension (the Python quality ratchet does; the shell gate sees a migration drop its rows)" "pyquality shellgate catalogue scripttests sbt" "$(plan scripts/identity-ratchet-report)"
check "the gating-checks registry runs its lint, and the lint specs" "newchecks sbt" "$(plan .github/gating-checks.tsv)"
# THE HEAVY ROWS: Main's integration-test rows and e2e (corpus), in the landing check only (PREPUSH_HEAVY_ROWS=1); e2e (rest)
# runs after landing, on Main (the owner, 2026-11-17, "B1")
heavy() { printf '%s\n' "$@" | PREPUSH_HEAVY_ROWS=1 "$REPO_ROOT/scripts/hooks/pre-push" --plan | grep -xE 'itrest|itidentity|e2ecorpus|e2e' | tr '\n' ' ' | sed 's/ $//'; }
check "THE HEAVY ROWS: none without PREPUSH_HEAVY_ROWS (the laptop's push)" "driftguards nosync sbt" "$(plan worker/src/main/scala/services/movies/A.scala)"
# the identity row (HardClusterConvergenceIntegrationSpec, ~40 s in the landing check) boots the worker's own code and
# reads its harness beside it: Main #2712/#2716/#2717 (2026-11-20) went red in it while 2130751d7, the harness's fix
# (worker/src/it/scala/HardClusterPasses.scala), ran only the rest row before landing
check "...a worker change runs both integration rows (the hard-cluster convergence boots the worker), never e2e (rest)" "itrest itidentity" "$(heavy worker/src/main/scala/services/movies/A.scala)"
check "...the hard-cluster convergence's own harness the identity row too" "itrest itidentity" "$(heavy worker/src/it/scala/HardClusterPasses.scala)"
check "...a testkit helper the identity row too, as the identity area" "itrest itidentity" "$(heavy testkit/src/main/scala/tools/MutableClock.scala)"
check "...a web change the rest row alone" "itrest" "$(heavy web/src/main/scala/controllers/A.scala)"
check "...an identity change the identity row too (e2e corpus's spec already runs in basic)" "itrest itidentity" "$(heavy identity/src/main/scala/services/identity/R.scala)"
check "...an integration spec runs the integration rows" "itrest" "$(heavy worker/src/it/scala/services/XIntegrationSpec.scala)"
check "...the build runs every row but e2e corpus (basic runs its spec)" "itrest itidentity" "$(heavy build.sbt)"
check "...an http-module change the rest rows, never the identity row (no identity digest lists an http/ source)" "itrest" "$(heavy http/src/main/scala/tools/RealHttpFetch.scala)"
check "...an HTTP fetcher left in common the identity row too, as any common source" "itrest itidentity" "$(heavy common/src/main/scala/tools/PacedHttpFetch.scala)"
check "...a base helper the identity row too: the resolver reads base's text folds" "itrest itidentity" "$(heavy base/src/main/scala/tools/TextNormalization.scala)"
check "...a docs change none" "" "$(heavy docs/landing-process.md)"
check "...a script no row runs none" "" "$(heavy scripts/ci/order-seed.sh)"
check "the hook itself (Python now) runs the Python ratchet and the self-tests, its own among them" "newchecks pyquality shellgate catalogue scripttests sbt" "$(plan scripts/hooks/pre-push)"
check "the hooks-path helper and install-hooks.sh, both exercised here, run the self-tests" "shellgate catalogue scripttests shellcheck sbt shellgate catalogue scripttests shellcheck sbt" \
  "$(plan scripts/hooks-path.sh) $(plan scripts/install-hooks.sh)"
check "an iOS view runs the Swift ratchet and the iOS compile check" "mobilequality ios" "$(plan ios/Kinowo/Views/FilmCard.swift)"
check "an Android-only change runs only the Kotlin ratchet" "mobilequality nosync" "$(plan android/app/src/main/java/pl/kinowo/ui/X.kt)"
check "a mobile or fleet script runs the shell gate and the self-tests" "shellgate catalogue scripttests shellcheck|shellgate catalogue scripttests shellcheck ios|shellgate scripttests" \
  "$(plan android/scripts/store-graphics.sh)|$(plan ios/scripts/x.sh)|$(plan infra/bin/x)"
check "the Swift and Kotlin ratchets' baselines and measure run them" "mobilequality|mobilequality|mobilequality" \
  "$(plan test/resources/swift-quality-baseline.tsv)|$(plan test/resources/kotlin-quality-baseline.tsv)|$(plan scripts/ci/mobile_quality_measure.py | tr ' ' '\n' | grep -x mobilequality)"
check "the shell gate's baseline and keeps run it" "shellgate|shellgate" \
  "$(plan test/resources/shell-baseline.tsv)|$(plan test/resources/shell-keeps.tsv)"
check "a roster generator runs the drift check and its self-tests" "drift catalogue scripttests" "$(plan data/uk/scripts/build_pages.py)"
check "a Nix file and a Terraform file run the declarative-config ratchet" "configquality|configquality" \
  "$(plan infra/nix/modules/fleet/default.nix)|$(plan infra/terraform/outputs.tf)"
check "the config ratchet's baselines and measure run it" "configquality|configquality" \
  "$(plan test/resources/nix-quality-baseline.tsv)|$(plan scripts/ci/config_quality_measure.py | tr ' ' '\n' | grep -x configquality)"
check "a design doc runs the checkable-estimates ratchet and the doc-refs guard" "estimates docrefs" "$(plan_all docs/design/x.md)"
check "CLAUDE.md, a skill and a deleted tool run the doc-refs guard" "docrefs|docrefs|docrefs" "$(plan_all CLAUDE.md | tr ' ' '\n' | grep -x docrefs)|$(plan_all .claude/skills/a/SKILL.md | tr ' ' '\n' | grep -x docrefs)|$(plan_all test/resources/doc-refs-allow.tsv)"
check "a top-level README runs nothing" "" "$(plan README.md)"
check "checks come out once each, in run order" "newchecks schedules driftguards eslint jsquality nosync shellgate snapshot catalogue scripttests actionlint shellcheck sbt" \
  "$(plan web/src/main/assets/js/a.js build.sbt scripts/x.sh .github/workflows/a.yml worker/src/main/scala/A.scala test/resources/fixtures/08-06-2026/y)"

check "the drift check's Python modules run the drift guards" "driftguards" \
  "$(plan scripts/ci/identity_drift_check_replay.py | tr ' ' '\n' | grep -x driftguards)"
check "a judgements change runs the judgements lint, and the identity area's tests" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/identity-judgements.tsv)"
check "an expected match runs them" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/identity-unmatched/expected-matches.tsv)"
check "a hard-cluster expectation runs it, and the identity area (the hard-cluster ratchet reads it)" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/corpus/expected-hard-clusters-pl.txt)"

# THE AREAS (the owner, 2026-10-26: no pre-merge CI; the basic tests, plus an area's own local tests when it is touched).
check "the resolver runs the identity area's tests" "driftguards nosync sbt identity" "$(plan identity/src/main/scala/services/identity/Resolver.scala)"
check "a worker identity adapter runs them" "driftguards nosync sbt identity" "$(plan worker/src/main/scala/services/tmdb/Adapter.scala)"
check "a title rule runs them" "driftguards sbt identity|driftguards nosync sbt identity" \
  "$(plan common/src/main/resources/title-rules.tsv)|$(plan common/src/main/scala/services/titles/rules/Rule.scala)"
check "the title normalizer runs them (it applies the title rules: Main #2266, a dropped venue row a scraper spec caught)" \
  "driftguards nosync sbt identity" "$(plan common/src/main/scala/services/titles/TitleNormalizer.scala)"
# Main #2515: a drift slice is what PopulationMonotonicitySpec and IdentityDriftSlicesSpec walk -- 97d260d67's slice would
# have walked only because its backlog row rode along
check "a drift slice runs the flip backlog check (the population walk over it), and the identity area (IdentityDriftSlicesSpec replays it)" "driftguards sbt flipbacklog identity" \
  "$(plan test/resources/fixtures/drift-slices/de/x-05c3cfc6/slice.json.gz)"
check "...and so do the flip backlog (with the identity area), the struck flips and the drift-gate seeds" \
  "allowlists driftguards sbt flipbacklog identity|flipbacklog|flipbacklog" \
  "$(plan test/resources/fixtures/identity-flip-backlog.tsv)|$(plan test/resources/fixtures/drift-gate-seeds.tsv)|$(plan scripts/ci/population_walk_diff.py | grep -o flipbacklog)"
check "the stamp carry table runs the stampcarry check (its rows proven again) and the sbt check (SharedFileLayoutSpec reads its merge=union row), and no identity area" "sbt stampcarry" \
  "$(plan test/resources/identity-stamp-carry.tsv)"
check "an identity spec runs them (and, a spec, the self-tests reading every spec)" "driftguards nosync scripttests sbt identity" "$(plan identity/src/test/scala/services/identity/agreement/MemoSpec.scala)"
# NO PAGE AREA (the owner, 2026-11-17, "B1"): the page specs and Playwright run after landing, on Main's page-tests rows
check "a template runs the sbt check (web compiles it, PageSnapshotSpec reads it), no page area; its inline script the JS ratchet, its markup the config one" "jsquality configquality sbt" "$(plan web/src/main/twirl/views/repertoire.scala.html)"
check "a stylesheet runs it" "sbt" "$(plan web/src/main/assets/css/main.css)"
check "a Playwright spec runs ESLint alone" "eslint" "$(plan page-tests-playwright/tests/card-tap.spec.ts)"
check "a page spec runs the sbt check" "nosync sbt" "$(plan web/src/page/scala/views/PageJsBehaviourSpec.scala)"
check "an identity and a page change run the identity area alone" "driftguards eslint jsquality nosync sbt identity" \
  "$(plan identity/src/main/scala/services/identity/R.scala web/src/main/assets/js/a.js)"
check "a web controller is neither area: the basic sbt check only" "nosync sbt" "$(plan web/src/main/scala/controllers/MovieController.scala)"
check "a worker source outside identity is neither area (the drift guards: a drift fix may be worker code)" "driftguards nosync sbt" "$(plan worker/src/main/scala/services/movies/A.scala)"
check "docs run only the doc-refs guard, no area" "docrefs" "$(plan_all docs/landing-process.md docs/design/x.txt)"
check "the lint itself runs it, the judgements' reader and the take files'" "judgements pyquality catalogue scripttests sbt judgements pyquality catalogue scripttests sbt judgements pyquality catalogue scripttests sbt" \
  "$(plan scripts/ci/identity_judgements_lint.py) $(plan scripts/ci/identity_judgements.py) $(plan scripts/ci/identity_takes.py)"
check "an unmatched-cluster capture runs the identity area's tests, not the lint" "driftguards sbt identity" "$(plan test/resources/fixtures/identity-unmatched/pl.json.gz)"
# WHAT THE IDENTITY SPECS READ BESIDE THE RESOLVER (2026-11-19, identity-impact-check hook: NO AREA): the capture readers
# of the worker's fixtures config, the hard-cluster seeds, the identity set's own scripts.* specs and the ratchet spec,
# and the test support they share -- a mutation of UnmatchedClusters' capture path failed the ratchet unseen
check "the capture reader runs the identity area's tests" "driftguards nosync sbt identity" "$(plan worker/src/fixtures/scala/tools/UnmatchedClusters.scala)"
check "...and so do the hard-cluster seeds" "driftguards sbt identity" "$(plan test/resources/fixtures/corpus/hard-clusters-seeds.tsv)"
check "...an identity script spec, the hard-cluster ratchet and the country scope" \
  "driftguards nosync scripttests sbt identity|driftguards nosync scripttests sbt identity|driftguards nosync scripttests sbt identity" \
  "$(plan worker/src/test/scala/scripts/IdentityRefitMeasureAllSpec.scala)|$(plan worker/src/test/scala/tools/HardClusterRatchetSpec.scala)|$(plan worker/src/test/scala/tools/CountryScope.scala)"
# WHAT THE IDENTITY SPECS READ BY CLASS ALONE (2026-11-19: NO AREA for a common/ model or a generic testkit helper): common's
# production code and the testkit select the identity area -- the test-impact selection then keeps only the specs whose
# classes reach the changed ones -- and nothing else of it (no drift guards); common's resources stay read by name only
check "a common model the identity area runs (no drift guards)" "nosync drift sbt identity" "$(plan common/src/main/scala/models/FilmId.scala)"
check "...a common tool and a common Java source too" "nosync sbt identity|nosync sbt identity" \
  "$(plan common/src/main/scala/tools/CacheKey.scala)|$(plan common/src/main/java/tools/A.java)"
check "...and the testkit's generic helpers, MutableClock and SpecClock" "nosync sbt identity|nosync sbt identity" \
  "$(plan testkit/src/main/scala/tools/MutableClock.scala)|$(plan testkit/src/main/scala/tools/SpecClock.scala)"
check "...but not a common resource no identity rule names (its readers are found by name)" "" "$(plan common/src/main/resources/genres.tsv)"
# 2026-12-12: the worker's test doubles outside services/identity/ that the identity specs build on (TestImpact.reach:
# ProjectedRows for ScopedProjectionEquivalenceSpec, TmdbStoreWrites for IdentityDriftSpec) ran no identity spec
check "a worker test double the identity specs build on runs the identity area" "nosync scripttests sbt identity|nosync scripttests sbt identity" \
  "$(plan worker/src/test/scala/services/movies/ProjectedRows.scala)|$(plan worker/src/test/scala/services/tmdb/TmdbStoreWrites.scala)"
check "...but another module's test tree does not" "nosync scripttests sbt" "$(plan web/src/test/scala/services/movies/ProjectedRows.scala)"
# AN IDENTITY CHANGE (agentctl's batch-alone rule, `--identity-change`): only a change that can move takes -- the
# resolver and its worker adapters, the title rules and words and the normalizer applying them, the judgements. The
# identity AREA runs for more (the specs' own trees, fixtures, common's code): those still batch (2026-11-19).
kinds() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --identity-change | tr '\n' ' ' | sed 's/ $//'; }
check "the resolver, an identity adapter, a title rule, the title words, the normalizer and the judgements are identity changes" \
  "identity|identity|identity|identity|identity|identity|identity" \
  "$(kinds identity/src/main/scala/services/identity/Resolver.scala)|$(kinds worker/src/main/scala/services/tmdb/A.scala)|$(kinds common/src/main/scala/services/titles/rules/Rule.scala)|$(kinds common/src/main/resources/title-words.tsv)|$(kinds common/src/main/resources/title-rules.tsv)|$(kinds common/src/main/scala/services/titles/TitleNormalizer.scala)|$(kinds test/resources/fixtures/identity-judgements.tsv)"
check "...a common model, a testkit helper, an identity spec, a capture or a slice is not, though the area runs for it" "||||" \
  "$(kinds common/src/main/scala/models/FilmId.scala)|$(kinds testkit/src/main/scala/tools/MutableClock.scala)|$(kinds identity/src/test/scala/services/identity/MemoSpec.scala)|$(kinds test/resources/fixtures/identity-unmatched/pl.json.gz)|$(kinds test/resources/fixtures/drift-slices/pl-a/expected.tsv)"
check "...and one take path among others makes the change one" "identity" "$(kinds web/src/main/scala/A.scala identity/src/main/scala/B.scala)"
# A file identity-slice or title-trace drops into old refs (their TOOL_FILES) is compiled into each tool's floor ref after
# landing, on Main's `identity-slice old-ref compile` row (the owner, 2026-11-21, "(5)": 1 catch in 27 landing checks, at
# a p90 of 20 min): no check before landing.
check "a file identity-slice drops into old refs runs no old-ref compile before landing (a fixtures tool: the identity area)" "driftguards nosync sbt identity" \
  "$(plan worker/src/fixtures/scala/tools/MemoLookups.scala)"
check "...nor one title-trace drops in (an identity test: the identity area's tests)" "driftguards nosync scripttests sbt identity" "$(plan worker/src/test/scala/services/identity/TitleTrace.scala)"

# `sbt compile` skips the Test and It configs: f20a6b5dd's new `protected def wire` made a worker
# it/ spec's local val ambiguous and reached CI unseen. The sbt check compiles the test configs of
# every module the push touches AND every module that depends on one, in its one sbt run.
# THE COUPLING RATCHET rides the sbt check (CLAUDE.md, Design rules): any deployed module's production source, the
# build, the baseline, the layer table or the ratchet selects it; a test source, a fixture or a script does not.
printf '\033[36m▸\033[0m pre-push --coupling-plan\n'
couplings() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --coupling-plan | tr '\n' ' ' | sed 's/ $//'; }
check "a production source of every deployed module selects the coupling step" \
  "geodata/src/main/scala/A.scala base/src/main/scala/A.scala http/src/main/scala/A.scala common/src/main/scala/A.scala identity/src/main/scala/A.scala scrapers/src/main/scala/A.scala worker/src/main/scala/A.scala web/src/main/scala/A.scala web/src/main/java/A.java" \
  "$(couplings geodata/src/main/scala/A.scala base/src/main/scala/A.scala http/src/main/scala/A.scala common/src/main/scala/A.scala identity/src/main/scala/A.scala scrapers/src/main/scala/A.scala worker/src/main/scala/A.scala web/src/main/scala/A.scala web/src/main/java/A.java)"
check "...so do the build, the baseline, the layer table, the exemption table and the ratchet" \
  "build.sbt coupling.sbt project/Coupling.scala test/resources/coupling-baseline.tsv test/resources/coupling-layers.tsv test/resources/coupling-exemptions.tsv scripts/ci/coupling_ratchet.py" \
  "$(couplings build.sbt coupling.sbt project/Coupling.scala test/resources/coupling-baseline.tsv test/resources/coupling-layers.tsv test/resources/coupling-exemptions.tsv scripts/ci/coupling_ratchet.py)"
check "...never test code, a test kit, a fixture, a template or a script" "" \
  "$(couplings worker/src/test/scala/A.scala testkit/src/main/scala/A.scala e2e/src/main/scala/A.scala worker/src/fixtures/scala/A.scala web/src/main/twirl/a.scala.html scripts/x.sh)"
check "the baseline alone runs the sbt check (where the coupling step rides)" "sbt" "$(plan test/resources/coupling-baseline.tsv)"
printf '\033[36m▸\033[0m pre-push --quality-plan\n'
qualities() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --quality-plan | tr '\n' ' ' | sed 's/ $//'; }
check "a production Scala source of every deployed module selects the quality step" \
  "geodata/src/main/scala/A.scala base/src/main/scala/A.scala http/src/main/scala/A.scala common/src/main/scala/A.scala identity/src/main/scala/A.scala scrapers/src/main/scala/A.scala worker/src/main/scala/A.scala web/src/main/scala/A.scala" \
  "$(qualities geodata/src/main/scala/A.scala base/src/main/scala/A.scala http/src/main/scala/A.scala common/src/main/scala/A.scala identity/src/main/scala/A.scala scrapers/src/main/scala/A.scala worker/src/main/scala/A.scala web/src/main/scala/A.scala)"
check "...and the measure, its dependencies, the baselines, the data tables, the ratchet and the naming lint do" \
  "quality/src/main/scala/quality/MethodMeasures.scala project/Dependencies.scala test/resources/complexity-baseline.tsv test/resources/length-baseline.tsv test/resources/duplication-baseline.tsv test/resources/quality-data-tables.tsv scripts/ci/quality_ratchet.py scripts/design-rules/naming_lint.py" \
  "$(qualities quality/src/main/scala/quality/MethodMeasures.scala project/Dependencies.scala test/resources/complexity-baseline.tsv test/resources/length-baseline.tsv test/resources/duplication-baseline.tsv test/resources/quality-data-tables.tsv scripts/ci/quality_ratchet.py scripts/design-rules/naming_lint.py)"
check "...and so does every Scala test source and kit (their clone groups are held: the test-duplication ratchet, 2026-12-09)" \
  "worker/src/test/scala/A.scala testkit/src/main/scala/A.scala" "$(qualities worker/src/test/scala/A.scala testkit/src/main/scala/A.scala)"
check "...but no tool, template, Java source or script does" "" \
  "$(qualities e2e/src/main/scala/A.scala web/src/main/java/A.java web/src/main/twirl/a.scala.html scripts/x.sh)"
# what the ratchet reads, exactly (landing-speed proposal 1, 2026-11-21): the measure's own tests decide no production row, but their own clones count
check "...the measure's own tests too" "quality/src/test/scala/quality/MethodMeasuresSpec.scala" "$(qualities quality/src/test/scala/quality/MethodMeasuresSpec.scala)"
check "a quality baseline alone runs the sbt check (where the quality step rides)" "sbt" "$(plan test/resources/complexity-baseline.tsv)"
check "...and so does the data-table declaration" "sbt" "$(plan test/resources/quality-data-tables.tsv)"
check "...and so does the ratchet (beside its self-tests)" "sbt" "$(plan scripts/ci/quality_ratchet.py | tr ' ' '\n' | grep -x sbt)"
check "...and the naming lint and the design rules' table and baseline" "sbt|sbt|sbt" "$(plan scripts/design-rules/naming_lint.py | tr ' ' '\n' | grep -x sbt)|$(plan test/resources/design-rules.tsv | tr ' ' '\n' | grep -x sbt)|$(plan test/resources/design-baseline.tsv | tr ' ' '\n' | grep -x sbt)"
check "the layer table alone runs the sbt check too: an \`allow\` row or a moved layer is judged by the ratchet" "sbt" \
  "$(plan test/resources/coupling-layers.tsv)"
check "...and so does the exemption table: an exemption row added is judged by the ratchet" "sbt" \
  "$(plan test/resources/coupling-exemptions.tsv)"
check "...and so do the frozen reference sets: a split claim is held to them" "sbt" \
  "$(plan test/resources/coupling-fanout-refs.tsv)"
check "...and so does the classification: a type moved into the data bucket is judged by the ratchet" "sbt" \
  "$(plan test/resources/coupling-collaborators.tsv)"

printf '\033[36m▸\033[0m pre-push --script-test-plan\n'
script_tests() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --script-test-plan | tr '\n' ' ' | sed 's/ $//'; }
check "a tool's edit selects its own self-test, per test (the land queue's read set, not one scripttests word)" \
  "1" "$(script_tests scripts/agent-procs | tr ' ' '\n' | grep -cx scripts/agent-procs-test.sh)"
# (its name built here: written out whole, this very test would name it, and so select itself)
check "...and a source no self-test reads selects none" "" \
  "$(script_tests "web/src/main/scala/controllers/$(printf 'Nobody%sReads' This).scala")"

printf '\033[36m▸\033[0m pre-push --compile-plan\n'
compiles() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --compile-plan | tr '\n' ' ' | sed 's/ $//'; }
check "a worker source compiles worker's Test and It configs, and e2e's tests over it" \
  "worker/Test/compile worker/It/compile e2e/Test/compile" "$(compiles worker/src/main/scala/A.scala)"
# A TEST TREE IS ITS MODULE'S TESTS' ALONE (2026-11-21): nothing compiles against another module's Test but the worker's
# It against repochecks' -- the build's dependsOn, held here -- so a test change compiles its own configs only
check "a worker it/ spec compiles worker's It config alone" "worker/It/compile" "$(compiles worker/src/it/scala/ASpec.scala)"
check "a worker spec compiles worker's Test and It (which extends it), not e2e" "worker/It/compile worker/Test/compile" \
  "$(compiles worker/src/test/scala/ASpec.scala)"
check "a common spec compiles common's tests alone, an identity spec identity's, a base spec base's" \
  "common/Test/compile|identity/Test/compile|base/Test/compile" \
  "$(compiles common/src/test/scala/ASpec.scala)|$(compiles identity/src/test/scala/ASpec.scala)|$(compiles base/src/test/scala/ASpec.scala)"
check "a web spec compiles web's Test and the It and Page configs extending it; a page spec Page alone" \
  "web/Test/compile web/It/compile web/Page/compile|web/Page/compile" \
  "$(compiles web/src/test/scala/ASpec.scala)|$(compiles web/src/page/scala/ASpec.scala)"
check "...and a common spec beside a common source adds nothing to the source's plan" "$(compiles common/src/main/scala/A.scala)" \
  "$(compiles common/src/main/scala/A.scala common/src/test/scala/ASpec.scala)"
check "the build has no module depending on another's tests but the worker's It on repochecks' (the narrowing's premise)" \
  'repochecks % "test->fixtures;it->test;it->fixtures")' \
  "$(grep -E '%[^%]*"[^"]*->(test|it|page)\b' "$REPO_ROOT/build.sbt" | grep -v '^ *//' | sed 's/^ *//; s/.*\(repochecks %\)/\1/')"
check "a web source compiles web's Test, It and Page configs, and e2e's tests" \
  "web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" "$(compiles web/app/A.scala)"
check "worker's fixtures config also compiles web's, whose Page config builds on it" \
  "worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles worker/src/fixtures/scala/tools/EnrichmentCache.scala)"
check "a scraper compiles the scrapers' tests and the worker's and e2e's over them" \
  "scrapers/Test/compile worker/Test/compile worker/It/compile e2e/Test/compile" "$(compiles scrapers/src/main/scala/services/cinemas/A.scala)"
check "a repository check compiles repochecks, and the worker's it/ deploy specs built on its specs" \
  "repochecks/Test/compile worker/It/compile" "$(compiles repochecks/src/test/scala/deploy/ASpec.scala)"
check "repochecks' fixtures compile the worker's tests too, whose deploy specs use them" \
  "repochecks/Test/compile worker/Test/compile worker/It/compile e2e/Test/compile" "$(compiles repochecks/src/fixtures/scala/deploy/RepoFile.scala)"
check "an e2e spec compiles e2e alone" "e2e/Test/compile" "$(compiles e2e/src/test/scala/A.scala)"
check "common compiles every module's test configs" \
  "common/Test/compile identity/Test/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles common/src/main/scala/A.scala)"
check "a geodata table adapter compiles what common does, every module over it" \
  "common/Test/compile identity/Test/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles geodata/src/main/scala/models/UsRosterData.scala)"
check "the build compiles every module's test configs" \
  "common/Test/compile identity/Test/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles build.sbt)"
check "an identity source compiles identity and every module built on it" \
  "identity/Test/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles identity/src/main/scala/services/identity/A.scala)"
check "a dashboard alone compiles nothing extra" "" \
  "$(compiles infra/nix/files/monitoring/grafana/dashboards/apps/kinowo-http.json)"

# The repo-reading lint specs ride the same sbt run, for the paths their row in scripts/hooks/lint-registry.tsv says they
# read (lint-registry-test.sh holds the registry complete).
printf '\033[36m▸\033[0m pre-push --lint-plan\n'
lints() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --lint-plan | tr '\n' ' ' | sed 's/ $//'; }
Always="common:tools.NoEnvLocalReadersSpec scrapers:services.cinemas.NoWallClockInClientsSpec web:deploy.GrafanaWebMetricCoverageSpec worker:deploy.GrafanaMetricCoverageSpec repochecks:deploy.NoSilencedGhCurlSpec repochecks:deploy.SharedMachineStateLintSpec worker:tools.NoWallClockInTestsSpec"
has() { case " $1 " in *" $2 "*) echo yes ;; *) echo no ;; esac; }
out="$(lints worker/src/main/scala/A.scala)"
check "a production Scala source runs the standing lints and the production-source scans, not a test-tree scan nor the workflow specs" \
  "yes yes yes no no" "$(has "$out" worker:tools.NoWallClockInTestsSpec) $(has "$out" repochecks:deploy.SharedMachineStateLintSpec) $(has "$out" worker:tools.NoUnboundedMongoReadSpec) $(has "$out" worker:tools.LoadIndependentTestsSpec) $(has "$out" repochecks:deploy.WorkflowPlanSpec)"
# A test-side path is what the test-tree scans read, and the code the lint specs compile with (their own code).
for changed in build.sbt web/src/test/scala/ASpec.scala worker/src/fixtures/scala/tools/X.scala; do
  out="$(lints "$changed")"
  # The script self-test and dispatch-gate specs spawn bash and git, so they are `it` specs now (unit specs reach no
  # real dependency, 2026-10-27): main's integration-test row runs them, this unit lint plan no longer can.
  check "$changed runs the literal-wait, raw-git, sleep and real-dependency lints, not the it-side self-test and dispatch-gate specs" \
    "yes yes yes yes no no" "$(has "$out" worker:tools.NoLiteralWaitBoundSpec) $(has "$out" repochecks:deploy.SharedMachineStateLintSpec) $(has "$out" worker:tools.NoSleepInTestsSpec) $(has "$out" worker:tools.NoRealDependenciesInUnitSpecsSpec) $(has "$out" worker:deploy.ScriptSelfTestsRunInCiSpec) $(has "$out" worker:deploy.ConvergenceDispatchGateSpec)"
done
out="$(lints worker/src/it/scala/XSpec.scala)"
check "an it/ spec runs the literal-wait, raw-git and sleep lints, not the unit-spec dependency lint (no unit spec is it)" \
  "yes yes yes no" "$(has "$out" worker:tools.NoLiteralWaitBoundSpec) $(has "$out" repochecks:deploy.SharedMachineStateLintSpec) $(has "$out" worker:tools.NoSleepInTestsSpec) $(has "$out" worker:tools.NoRealDependenciesInUnitSpecsSpec)"
# ...but a script, workflow, skill or CLAUDE.md is none of theirs: each row reads what its spec opens (the owner,
# 2026-11-21: the `@repo` rows these once selected made every two changes share a lint in agentctl's MINIMAL RECHECKS)
for changed in scripts/x.sh .github/workflows/x.yml .claude/skills/x/SKILL.md CLAUDE.md; do
  out="$(lints "$changed")"
  check "$changed runs none of the test-tree scans (the standing ones aside)" "no no no yes" \
    "$(has "$out" worker:tools.NoLiteralWaitBoundSpec) $(has "$out" worker:tools.NoSleepInTestsSpec) $(has "$out" worker:tools.NoRealDependenciesInUnitSpecsSpec) $(has "$out" repochecks:deploy.SharedMachineStateLintSpec)"
done
out="$(lints scripts/x.sh)"
check "...a script runs the specs reading scripts, not the common source lints" "yes no" \
  "$(has "$out" repochecks:deploy.IdentityTakesWiringSpec) $(has "$out" common:tools.SourceControlCharactersLintSpec)"
out="$(lints infra/nix/modules/roles/k3s-server.nix)"
check "...a spec's own read without the manifests: not a spec that needs the GitOps manifests, nor one that boots a server" "no no" \
  "$(has "$out" repochecks:deploy.NodeCpuBudgetSpec) $(has "$out" worker:deploy.FixtureServerBootSpec)"
out="$(PREPUSH_GITOPS=1 lints infra/nix/modules/roles/k3s-server.nix)"
check "...the GitOps manifests in place (PREPUSH_GITOPS=1), the specs reading them too, still none that boots a server" "yes no" \
  "$(has "$out" repochecks:deploy.NodeCpuBudgetSpec) $(has "$out" worker:deploy.FixtureServerBootSpec)"
# A @gitops row naming paths of its own (the alert-rule specs read the rules AND the worker overlays) is still a GitOps
# reader: without the manifests in place it is left out, never run against a checkout that lacks them (2026-11-10: a
# rules-only push ran CinemaScrapeStalenessAlertSpec with no infra/kubernetes, red in CI's pre-commit check).
check "a rules-only push leaves the GitOps-reading alert specs out without the manifests, and runs them with them" "no yes" \
  "$(has "$(lints infra/nix/files/monitoring/rules/x.rules)" worker:deploy.CinemaScrapeStalenessAlertSpec) $(has "$(PREPUSH_GITOPS=1 lints infra/nix/files/monitoring/rules/x.rules)" worker:deploy.CinemaScrapeStalenessAlertSpec)"
check "PREPUSH_SKIP=lintspecs drops them, keeping the standing lints" "$Always" \
  "$(PREPUSH_SKIP=lintspecs lints scripts/x.sh)"
check "an iOS-only push selects no sbt check" "mobilequality ios" "$(plan ios/Kinowo/Views/A.swift)"
check "a Python self-test runs the self-tests, and the sbt check for the self-test lint" "scripttests sbt" "$(plan scripts/ci/x_test.py)"
check "worker's fixtures config selects the sbt check, and the identity area (its capture readers)" "driftguards sbt identity" "$(plan worker/src/fixtures/resources/x.json)"

# ── Running for real, over a scratch clone: what is judged, and what is not silently passed ──
# The plan modes never read the root checkout's state: its full `git status` made each plan call cost a whole-tree rehash
# in a Linux container's bind mount (pre-push-test.sh ran past its 600 s bound there, 2026-10-18).
printf '\033[36m▸\033[0m pre-push plan modes\n'
# agentctl's combined-tree verification (--verify-only): the unit tests of every module the paths touch
printf '\033[36m▸\033[0m pre-push --unit-plan\n'
units() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --unit-plan | tr '\n' '|' | sed 's/|$//'; }
check "a common source runs common's unit tests alone (the compile covers its dependents)" "common/Test/test" \
  "$(units common/src/main/scala/A.scala)"
# the worker's rest row as build.sbt's WORKER_ROW defines it: outside the identity row's prefixes and the heavy rows,
# plus the identity suites the rest row runs instead (WorkerRestSuites: a drift-slice shard), read from the build
check "a worker test file runs the worker's rest unit row as build.sbt defines it, never its heavy rows" \
  "worker/testOnly * -services.identity.* -scripts.* -tools.*|worker/testOnly scripts.IdentityDriftSlicesShard3Spec" \
  "$(units worker/src/test/scala/services/ASpec.scala)"
check "a worker identity-row spec the paths change runs by name" \
  "worker/testOnly * -services.identity.* -scripts.* -tools.*|worker/testOnly scripts.IdentityDriftSlicesShard3Spec services.identity.XSpec scripts.YSpec" \
  "$(units worker/src/test/scala/services/identity/XSpec.scala worker/src/test/scala/scripts/YSpec.scala)"
check "...a rest-row suite the paths change, once" \
  "worker/testOnly * -services.identity.* -scripts.* -tools.*|worker/testOnly scripts.IdentityDriftSlicesShard3Spec" \
  "$(units worker/src/test/scala/scripts/IdentityDriftSlicesShard3Spec.scala)"
check "a resource counts, each module once, in dependency order" "scrapers/Test/test|web/Test/test" \
  "$(units web/src/main/A.scala scrapers/src/test/resources/x.json web/src/test/scala/B.scala)"
# the universe a test-side reader's tests (TestImpact's READS lines) join the verification from, in any module: every
# module's unit tests, the worker's every suite but its heavy rows' (its source lints are its identity row's tools.*)
check "every module's unit tests are the readers' universe, the worker's less its heavy rows, read from the build" \
  "base/Test/test|http/Test/test|common/Test/test|identity/Test/test|testkit/Test/test|scrapers/Test/test|repochecks/Test/test|web/Test/test|worker/testOnly * -services.identity.IdentitySliceCasesSpec" \
  "$("$REPO_ROOT/scripts/hooks/pre-push" --unit-universe | tr '\n' '|' | sed 's/|$//' | sed 's/IdentitySliceCasesSpec .*/IdentitySliceCasesSpec/')"
# the lints walking every module's sources, which join a verification no selection narrowed: each module's, less what
# the plan and the lint specs already run
sourcelints() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --source-lints "common:tools.DeepExpressionLintSpec"; }
check "every module's source-walking lints, by the walkers they are built on" "1 1 1" \
  "$(sourcelints scrapers/Test/test | grep -c '^worker/testOnly .*tools\.NoDefaultZoneSpec') $(sourcelints scrapers/Test/test | grep -c '^common/testOnly .*testsupport\.ModuleSourcesSpec') $(sourcelints | grep -c '^identity/testOnly .*services\.identity\.ReaderNamesSpec\b')"
check "...less a module the plan runs whole, a class it names, and a lint spec the run runs" "0 0 0" \
  "$(sourcelints common/Test/test | grep -c '^common/') $(sourcelints 'worker/testOnly scripts.A tools.NoDefaultZoneSpec' | grep -c 'NoDefaultZoneSpec') $(sourcelints | grep -c DeepExpressionLintSpec)"
check "no module path, no unit tests (e2e is the heavy rows')" "" \
  "$(units docs/a.md scripts/x.sh e2e/src/test/scala/A.scala geodata/src/main/scala/G.scala worker/README.md)"

planrepo="$testroot/planrepo"; mkdir -p "$planrepo/scripts/hooks"
scratch_repo "$planrepo"
for f in hooks/pre-push hooks-path.sh; do cp "$REPO_ROOT/scripts/$f" "$planrepo/scripts/$f"; done; spec_copy_conventions "$planrepo/scripts"; spec_copy_hook_files "$planrepo/scripts"
printf '#!/usr/bin/env bash\necho checked >> "%s/root-checked"\n' "$planrepo" > "$planrepo/scripts/root-checkout-check"
chmod +x "$planrepo/scripts/root-checkout-check"
scratch_git "$planrepo" add -A; scratch_git "$planrepo" commit -qm base
for mode in --plan --compile-plan --unit-plan --lint-plan --script-test-plan; do
  (cd "$planrepo" && printf 'scripts/x.sh\n' | scripts/hooks/pre-push "$mode" > /dev/null 2>&1)
done
check "the plan modes never run the root-checkout check" "0" "$(cat "$planrepo/root-checked" 2>/dev/null | wc -l | tr -d ' ')"
check "a build.sbt whose worker rows the unit plan cannot read fails closed: a command sbt refuses, never a silent row" \
  "worker/build.sbt-WORKER_ROW-unreadable" \
  "$(cd "$planrepo" && printf 'worker/src/test/scala/ASpec.scala\n' | scripts/hooks/pre-push --unit-plan | tr '\n' '|' | sed 's/|$//')"
check "...and so does the readers' universe: never the worker's heavy rows by a build it cannot read" \
  "worker/build.sbt-HeavyRows-unreadable" \
  "$(cd "$planrepo" && scripts/hooks/pre-push --unit-universe | tail -1)"
check "with no local-tests.txt beside the hook, no area is selected" "driftguards nosync sbt" \
  "$(cd "$planrepo" && printf 'identity/src/main/scala/A.scala\n' | scripts/hooks/pre-push --plan | tr '\n' ' ' | sed 's/ $//')"

printf '\033[36m▸\033[0m pre-push over a scratch repository\n'
if command -v shellcheck >/dev/null; then
  scratch="$testroot/scratch"; mkdir -p "$scratch"
  repo="$scratch/repo"
  mkdir -p "$repo/scripts/hooks"
  scratch_repo "$repo"
  cp "$REPO_ROOT/scripts/hooks/pre-push" "$REPO_ROOT/scripts/hooks/lint-registry.tsv" "$REPO_ROOT/scripts/hooks/lint-registry-missing" "$repo/scripts/hooks/"; cp "$REPO_ROOT/scripts/hooks-path.sh" "$repo/scripts/hooks-path.sh"; spec_copy_conventions "$repo/scripts"; spec_copy_hook_files "$repo/scripts"
  for f in sbt-warm jvm-gate jvm_gate_cli.py gate_run.py gov_run.py stall-watch stall_watch.py zinc_orphans.py; do
    cp "$REPO_ROOT/scripts/$f" "$repo/scripts/$f"
  done
  mkdir -p "$repo/scripts/lib"; cp -R "$REPO_ROOT"/scripts/lib/. "$repo/scripts/lib/"   # sbt-warm's Python modules
  printf '#!/usr/bin/env bash\necho "$1"\n' > "$repo/a.sh"
  scratch_git "$repo" add -A; scratch_git "$repo" commit -qm base
  base="$(scratch_git "$repo" rev-parse HEAD)"
  # The PUSHED commit adds a warning (an unused variable); the working tree then fixes it.
  printf '#!/usr/bin/env bash\nunused=1\necho "$1"\n' > "$repo/a.sh"
  scratch_git "$repo" commit -qam "adds a warning"
  head="$(scratch_git "$repo" rev-parse HEAD)"
  printf '#!/usr/bin/env bash\necho "$1"\n' > "$repo/a.sh"

  (cd "$repo" && scripts/hooks/pre-push --range "$base..$head" >/dev/null 2>&1); code=$?
  check "judges the commits being pushed, not a working tree that has moved on" "1" "$code"
  check "leaves the working tree as it was" "0" "$(grep -c unused "$repo/a.sh")"
  check "leaves no temporary worktree behind" "1" "$(scratch_git "$repo" worktree list | wc -l | tr -d ' ')"

  # The other way round: the pushed commit is clean, the working tree is dirty with a warning.
  scratch_git "$repo" commit -qam "fixes it"; fixed="$(scratch_git "$repo" rev-parse HEAD)"
  printf '#!/usr/bin/env bash\nunused=1\necho "$1"\n' > "$repo/a.sh"
  (cd "$repo" && scripts/hooks/pre-push --range "$base..$fixed" >/dev/null 2>&1); code=$?
  check "passes a clean pushed commit whatever the working tree holds" "0" "$code"
  # the hook's test list lives beside it but is no shell script: shellcheck skips it (SC2148 on its prose otherwise)
  scratch_git "$repo" checkout -q -- a.sh
  echo '# prose, no shebang' > "$repo/scripts/hooks/local-tests.txt"
  scratch_git "$repo" add scripts/hooks/local-tests.txt; scratch_git "$repo" commit -qm "a test list"
  (cd "$repo" && PREPUSH_SKIP="scripttests sbt" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1); code=$?
  check "shellcheck skips scripts/hooks/local-tests.txt" "0" "$code"
  scratch_git "$repo" reset -q --hard HEAD~1
  printf '# prose, no shebang\nworker:tools.XSpec\t*\n' > "$repo/scripts/hooks/a-table.tsv"
  scratch_git "$repo" add scripts/hooks/a-table.tsv; scratch_git "$repo" commit -qm "a table beside the hook"
  (cd "$repo" && PREPUSH_SKIP="scripttests sbt" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1); code=$?
  check "...and a .tsv table beside the hook (lint-registry.tsv)" "0" "$code"
  scratch_git "$repo" reset -q --hard HEAD~1
  printf '# what the hook supports, no shebang\nland-refs\n' > "$repo/scripts/hooks/pre-push-capabilities"
  scratch_git "$repo" add scripts/hooks/pre-push-capabilities; scratch_git "$repo" commit -qm "the capabilities beside the hook"
  (cd "$repo" && PREPUSH_SKIP="scripttests sbt" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1); code=$?
  check "...and a table with no extension and no shebang (pre-push-capabilities)" "0" "$code"
  scratch_git "$repo" reset -q --hard HEAD~1
  check "...and removes its temporary worktree on success too" "1" "$(scratch_git "$repo" worktree list | wc -l | tr -d ' ')"
  scratch_git "$repo" checkout -q -- a.sh

  # A symbolic end (`--range A..HEAD`) is the same commit as the checkout: checked in place.
  printf '#!/usr/bin/env bash\necho "$1"\n' > "$repo/b.sh"
  scratch_git "$repo" add b.sh; scratch_git "$repo" commit -qm "adds b"
  out="$(cd "$repo" && scripts/hooks/pre-push --range "$fixed..HEAD" 2>&1)"
  check "checks a clean checkout in place, even when the range names it symbolically" "1 0" \
    "$(printf '%s\n' "$out" | grep -c 'shellcheck ok') $(printf '%s\n' "$out" | grep -c 'temporary checkout')"

  # A LIVE sbt in the checkout (the DevPanel's `sbt web/run`) recompiles into the same target/
  # the moment a request arrives after a merge. Two Zincs over one classes dir delete and rewrite
  # each other's class files, and the hook's run then loaded a class the other had just deleted
  # (NoClassDefFoundError: services/movies/MovieRepository$, twice on 2026-09-26). So with one
  # running, the sbt check moves to a temporary checkout of its own.
  mkdir -p "$scratch/bin"
  # a java that runs: the sbt check wants one beside sbt (CI's script-test container has none)
  printf '#!/bin/sh\nexit 0\n' > "$scratch/bin/java"; chmod +x "$scratch/bin/java"
  # The test-config compiles ride the lints' ONE sbt run, ahead of them.
  printf '#!/usr/bin/env bash\nprintf "%%s\\n" "$@" > "%s/sbt-args"\n' "$scratch" > "$scratch/bin/sbt"; chmod +x "$scratch/bin/sbt"
  # the build whose WORKER_ROW the unit plan reads the worker's rest row from
  cp "$REPO_ROOT/build.sbt" "$repo/build.sbt"; scratch_git "$repo" add build.sbt; scratch_git "$repo" commit -qm "the build"
  mkdir -p "$repo/worker/src/it/scala"; echo 'object B' > "$repo/worker/src/it/scala/B.scala"
  scratch_git "$repo" add worker; scratch_git "$repo" commit -qm "adds a worker it/ source"
  (cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "a worker it/ push compiles its It config in the lints' one sbt invocation" \
    "worker/It/compile" \
    "$(grep -E '^[a-z0-9]+/[A-Za-z]+/compile$' "$scratch/sbt-args" 2>/dev/null | tr '\n' ' ' | sed 's/ $//')"
  check "...ahead of the lints, which still run" "1" "$(grep -c 'worker/Test/testOnly' "$scratch/sbt-args" 2>/dev/null)"
  check "...and runs no unit tests (the landing check's are its areas')" "0" \
    "$(grep -c '^worker/testOnly \* -services' "$scratch/sbt-args" 2>/dev/null)"
  rm -f "$scratch/sbt-args"
  (cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --verify-only "HEAD~1..HEAD" >/dev/null 2>&1)
  # (the unit row's `*` leaves the worker's GitOps-reading specs out: nothing fetched the manifests)
  check "--verify-only (agentctl's combined tree) compiles the same and runs the worker's unit row in that one run" "1 1" \
    "$(grep -c '^worker/It/compile$' "$scratch/sbt-args" 2>/dev/null) $(grep -cx 'worker/testOnly \* -services.identity.\* -scripts.\* -tools.\* -deploy.CinemaScrapeStalenessAlertSpec -deploy.WorkerRolloutStaggerSpec -deploy.WorkerScrapeCadenceConfigSpec -services.tasks.ScrapeCadenceSustainabilitySpec' "$scratch/sbt-args" 2>/dev/null)"
  # NO SPEC READS THE GITOPS MANIFESTS THIS RUN DID NOT FETCH (precommit-check 44355591693, 2026-11-18): the basic line
  # `repochecks/testOnly deploy.* -<a hand-kept list>` missed NodePodsSpec and FluxWebhookReceiverSpec, so every sbt
  # check ran them whether or not infra/bin/fetch-gitops had run -- against a stale checkout on the laptop and ci-runner
  # (green), against none on a fresh GitHub runner (red), for a web change that reads no manifest. Without the fetch,
  # the hook leaves every `@gitops` row's spec out of each testOnly line whose patterns select it, from the registry.
  cp "$REPO_ROOT/scripts/hooks/local-tests.txt" "$repo/scripts/hooks/local-tests.txt"
  scratch_git "$repo" add scripts/hooks/local-tests.txt; scratch_git "$repo" commit -qm "the real basic set"
  mkdir -p "$repo/web/src/main/scala"; echo 'object W' > "$repo/web/src/main/scala/W.scala"
  scratch_git "$repo" add web; scratch_git "$repo" commit -qm "a web change no manifest-reading spec reads"
  rm -f "$scratch/sbt-args"
  (cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  gitops_unfetched=""
  while IFS=$'\t' read -r row reads _; do
    case "$row" in ''|'#'*) continue ;; esac
    case " $reads " in *" @gitops "*) ;; *) continue ;; esac
    module="${row%%:*}" spec="${row#*:}"
    while IFS= read -r line; do
      case "$line" in "$module"/testOnly\ *|"$module"/Test/testOnly\ *) ;; *) continue ;; esac
      selected=0
      set -f
      # shellcheck disable=SC2086 # the line's words, a pattern among them matched below, never expanded
      for word in ${line#*testOnly }; do
        # shellcheck disable=SC2254 # the line's patterns and exclusions, matched as patterns
        case "$word" in
          --) break ;;
          -*) case "$spec" in ${word#-}) selected=0; break ;; esac ;;
          *) case "$spec" in $word) selected=1 ;; esac ;;
        esac
      done
      set +f
      [ "$selected" = 0 ] || gitops_unfetched="$gitops_unfetched $row"
    done < "$scratch/sbt-args"
  done < "$REPO_ROOT/scripts/hooks/lint-registry.tsv"
  check "a push the manifests are not fetched for runs no @gitops spec in the sbt check, the basic deploy.* line included" \
    "1 " "$(grep -c '^repochecks/testOnly deploy\.\*' "$scratch/sbt-args" 2>/dev/null) ${gitops_unfetched# }"
  scratch_git "$repo" reset -q --hard HEAD~2
  # The specs reading the GitOps manifests run once infra/bin/fetch-gitops has put them in place; when it cannot (GitHub
  # unreachable), the push is blocked, never checked against a stale checkout.
  mkdir -p "$repo/repochecks/src/test/scala/deploy" "$repo/infra/bin"
  echo 'class NodeCpuBudgetSpec' > "$repo/repochecks/src/test/scala/deploy/NodeCpuBudgetSpec.scala"
  printf '#!/usr/bin/env bash\necho "$KINOWO_GITOPS_DEST" > "%s/gitops-dest"\n' "$scratch" > "$repo/infra/bin/fetch-gitops"
  chmod +x "$repo/infra/bin/fetch-gitops"
  scratch_git "$repo" add repochecks infra; scratch_git "$repo" commit -qm "adds a GitOps-reading spec"
  rm -f "$scratch/sbt-args"
  out="$(cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" 2>&1)"
  check "fetches the GitOps manifests into the checkout the lints run in" "$(cd "$repo" && pwd -P)/infra/kubernetes" \
    "$(cat "$scratch/gitops-dest" 2>/dev/null | sed "s|^$repo|$(cd "$repo" && pwd -P)|")"
  check "...and runs the specs reading them" "1" "$(grep -c 'deploy.NodeCpuBudgetSpec' "$scratch/sbt-args" 2>/dev/null)"
  printf '#!/usr/bin/env bash\nexit 1\n' > "$repo/infra/bin/fetch-gitops"
  echo '// unreachable' >> "$repo/repochecks/src/test/scala/deploy/NodeCpuBudgetSpec.scala"
  scratch_git "$repo" commit -qam "the manifests unreachable"
  rm -f "$scratch/sbt-args"
  out="$(cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" 2>&1)"
  rc="$(cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1; echo $?)"
  # a failed fetch leaves the checkout STALE (movies-gitops 24a5162, 2026-10-21: specs read a probe main no longer had)
  check "unreachable: BLOCKS the push, naming the stale manifests and the fix, never runs the specs on them" "1 0 1 1" \
    "$rc $(grep -c 'deploy.NodeCpuBudgetSpec' "$scratch/sbt-args" 2>/dev/null) $(printf '%s\n' "$out" | grep -c 'GitOps manifests STALE') $(printf '%s\n' "$out" | grep -c 'PREPUSH_SKIP=lintspecs')"
  # ...and a push touching only what a @gitops row's own paths name (an alert rule and its test) fetches them too: the fetch
  # follows every spec that reads the manifests, not only the repo-reading ones.
  printf '#!/usr/bin/env bash\necho "$KINOWO_GITOPS_DEST" > "%s/gitops-dest"\n' "$scratch" > "$repo/infra/bin/fetch-gitops"
  mkdir -p "$repo/infra/nix/files/monitoring/rules"; echo '---' > "$repo/infra/nix/files/monitoring/rules/x.rules"
  scratch_git "$repo" add infra; scratch_git "$repo" commit -qm "an alert rule, the manifests reachable again"
  mkdir -p "$repo/infra/test/alert-rules"; echo '---' >> "$repo/infra/nix/files/monitoring/rules/x.rules"
  echo 'tests: []' > "$repo/infra/test/alert-rules/x.yml"
  scratch_git "$repo" add infra; scratch_git "$repo" commit -qm "an alert rule and its promtool test, nothing repo-read"
  rm -f "$scratch/sbt-args" "$scratch/gitops-dest"
  (cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "an alert-rule push fetches the GitOps manifests and runs the alert specs reading them" "1 1" \
    "$([ -s "$scratch/gitops-dest" ] && echo 1 || echo 0) $(grep -c 'deploy.CinemaScrapeStalenessAlertSpec' "$scratch/sbt-args" 2>/dev/null)"
  printf '#!/usr/bin/env bash\npwd -P > "%s/sbt-ran-in"\n' "$scratch" > "$scratch/bin/sbt"
  mkdir -p "$repo/src"; echo 'object A' > "$repo/src/A.scala"
  scratch_git "$repo" add src/A.scala; scratch_git "$repo" commit -qm "adds a Scala source"
  scala="$(scratch_git "$repo" rev-parse HEAD)"
  (cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "with no other sbt in the checkout, the sbt check runs in place, warm" \
    "$(cd "$repo" && pwd -P)" "$(cat "$scratch/sbt-ran-in")"
  # git runs the hook with the pushed repository's GIT_DIR / GIT_INDEX_FILE / GIT_WORK_TREE exported;
  # a check that inherited them would aim every scratch repository of its own at this one.
  printf '#!/usr/bin/env bash\necho "${GIT_DIR-unset} ${GIT_INDEX_FILE-unset} ${GIT_WORK_TREE-unset}" > "%s/sbt-saw"\n' "$scratch" \
    > "$scratch/bin/sbt"
  (cd "$repo" && GIT_DIR="$repo/.git" GIT_INDEX_FILE="$repo/.git/index" GIT_WORK_TREE="$repo" \
     PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "a check does not inherit the git environment the hook was handed" "unset unset unset" \
    "$(cat "$scratch/sbt-saw" 2>/dev/null)"
  printf '#!/usr/bin/env bash\npwd -P > "%s/sbt-ran-in"\n' "$scratch" > "$scratch/bin/sbt"

  (cd "$repo" && exec -a "java -jar /fake/sbt-launch.jar web/run" sleep 300) &
  live_sbt=$!
  # The hook finds it by name: wait until the background shell has exec'd under it, or a busy
  # runner's hook looks before it has, and checks in place (Main run 36374330375).
  wait_until "the fake sbt exec'd under its launcher name" 'ps -o args= -p "$live_sbt" 2>/dev/null | grep -q "fake/sbt-launch.jar"'
  rm -f "$scratch/sbt-ran-in"
  out="$(cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "$scala~1..$scala" 2>&1)"
  kill "$live_sbt" 2>/dev/null; wait "$live_sbt" 2>/dev/null
  ran_in="$(cat "$scratch/sbt-ran-in" 2>/dev/null)"
  check "with a live sbt in the checkout, the sbt check runs in a checkout of its own" \
    "elsewhere" "$([ -n "$ran_in" ] && [ "$ran_in" != "$(cd "$repo" && pwd -P)" ] && echo elsewhere || echo "in place: $ran_in")"
  check "...and says which process it is stepping around" "1" \
    "$(printf '%s\n' "$out" | grep -c "sbt (pid $live_sbt)")"

  # The checkout's KEPT sbt server (scripts/sbt-warm, `sbt --client`) is no rival compiler: the check runs through it,
  # in place and warm, instead of in a cold temporary checkout -- and through scripts/sbt-warm itself, holding the
  # checkout's busy lock as any call does: a bare `sbt --client` held none, so the server's keeper, seeing it idle, could
  # stop it mid-check ("sbt server disconnected", 2026-10-19). sbt-warm's state, slots and keeper are the spec's own.
  export KINOWO_SBT_WARM_STATE="$scratch/sbt-warm" KINOWO_SBT_CACHE="$scratch/sbt-cache" KINOWO_IDENTITY_CACHE="$scratch/identity" KINOWO_JVM_GATE_FOLLOW_MAIN=0 \
    KINOWO_SBT_WARM_KEEPER_POLL=0.2 KINOWO_SBT_WARM_KEEPER_GRACE_SECONDS=1
  cat > "$scratch/bin/sbt" <<STUB
#!/usr/bin/env bash
echo "\$(pwd -P) \$1" > "$scratch/sbt-ran-in"
python3 -I -B -c 'import fcntl, glob, sys
for f in glob.glob(sys.argv[1] + "/*.busy"):
    try:
        fcntl.flock(open(f, "a"), fcntl.LOCK_EX | fcntl.LOCK_NB); print("free")
    except OSError:
        print("held")' "$scratch/sbt-warm" > "$scratch/sbt-busy"
STUB
  (cd "$repo" && exec -a "java -jar /fake/sbt-launch.jar --detach-stdio" sleep 300) &
  live_sbt=$!
  wait_until "the fake kept sbt server exec'd under its launcher name" 'ps -o args= -p "$live_sbt" 2>/dev/null | grep -q "fake/sbt-launch.jar --detach"'
  rm -f "$scratch/sbt-ran-in"
  out="$(cd "$repo" && PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "$scala~1..$scala" 2>&1)"
  kill "$live_sbt" 2>/dev/null; wait "$live_sbt" 2>/dev/null
  check "with the checkout's kept sbt server, the sbt check runs through it, in place" \
    "$(cd "$repo" && pwd -P) --client" "$(cat "$scratch/sbt-ran-in" 2>/dev/null)"
  check "...through scripts/sbt-warm, holding the checkout's busy lock while it runs" "held" "$(cat "$scratch/sbt-busy" 2>/dev/null)"
  printf '#!/usr/bin/env bash\npwd -P > "%s/sbt-ran-in"\n' "$scratch" > "$scratch/bin/sbt"

  # Pushed from a worktree, git hands the hook GIT_DIR for THAT worktree. Left exported into the
  # temporary checkout, every git a check runs there read the pushing worktree's HEAD and index:
  # the drift check's `git status` and the snapshot stamp's `git ls-files` judged the wrong tree.
  echo c > "$repo/c.txt"; scratch_git "$repo" add c.txt; scratch_git "$repo" commit -qm "moves HEAD past the pushed commit"
  printf '#!/usr/bin/env bash\ngit rev-parse HEAD > "%s/sbt-saw-head"\n' "$scratch" > "$scratch/bin/sbt"
  (cd "$repo" && GIT_DIR="$(pwd)/.git" PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "$scala~1..$scala" >/dev/null 2>&1)
  check "with git's GIT_DIR exported, a check in the temporary checkout sees the pushed commit" \
    "$scala" "$(cat "$scratch/sbt-saw-head" 2>/dev/null)"

  # A judgements change: the judgements lint reads the last convergence leg's served takes, and replays the takes the
  # push newly judges wrong at the PUSHED code (--replay-head), so a push that judges a take wrong and cures it lands.
  mkdir -p "$repo/scripts/ci" "$repo/test/resources/fixtures"
  printf '#!/usr/bin/env python3\nimport sys\nopen("%s/lint-args", "w").write(" ".join(sys.argv[1:]))\n' "$scratch" \
    > "$repo/scripts/ci/identity_judgements_lint.py"
  printf 'country\tvenue\trawTitle\tfilm\tverdict\tstate\tscope\tfilmTitle\treason\tjudged\tevidence\n' \
    > "$repo/test/resources/fixtures/identity-judgements.tsv"
  scratch_git "$repo" add -A; scratch_git "$repo" commit -qm "judgements"
  printf 'de\tUnion\tDer Diplomat\ttmdb:1\twrong\topen\t\t\t\t2026-10-14\t\n' >> "$repo/test/resources/fixtures/identity-judgements.tsv"
  scratch_git "$repo" commit -qam "judges a take wrong"
  (cd "$repo" && GH_IMC="[$(printf '{"databaseId":7,"status":"completed","conclusion":"success","url":"u"}')]" \
     PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "a judgements push replays its newly-wrong served takes at the pushed code" "1 1 1" \
    "$(grep -c -- '--served .*de.json.gz' "$scratch/lint-args") $(grep -c -- '--before' "$scratch/lint-args") $(grep -c -- '--replay-head' "$scratch/lint-args")"
  # Agents push at once, and their hooks share the served-takes cache in the common git dir: a download finishing
  # second must neither nest itself inside the first one's directory nor hand the lint the same leg's takes twice.
  (cd "$repo" && GH_DOWNLOAD_RACE=1 GH_IMC="[$(printf '{"databaseId":8,"status":"completed","conclusion":"success","url":"u"}')]" \
     PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "a served-takes download racing another hook's for the same run hands the lint one copy of each leg" "1 0" \
    "$(tr ' ' '\n' < "$scratch/lint-args" | grep -c 'de.json.gz$') $(find "$repo/.git/kinowo-cache/served-takes" -name '*.part*' | wc -l | tr -d ' ')"

  # A judgements change in a mass push: grep -q quit at the judgements path, the printf of the rest died of SIGPIPE, and
  # under pipefail the push read as touching no judgements -- the lint ran without the served takes.
  mkdir -p "$repo/zz-mass"
  for i in $(seq 1 3000); do : > "$repo/zz-mass/a-path-with-a-name-long-enough-to-fill-the-pipe-$i.txt"; done
  printf 'de\tUnion\tDer Spion\ttmdb:2\twrong\topen\t\t\t\t2026-10-14\t\n' >> "$repo/test/resources/fixtures/identity-judgements.tsv"
  scratch_git "$repo" add -A; scratch_git "$repo" commit -qm "judges a take wrong beside thousands of paths"
  rm -f "$scratch/lint-args"
  (cd "$repo" && GH_IMC="[$(printf '{"databaseId":7,"status":"completed","conclusion":"success","url":"u"}')]" \
     PATH="$scratch/bin:$PATH" scripts/hooks/pre-push --range "HEAD~1..HEAD" >/dev/null 2>&1)
  check "a judgements push of thousands of paths still hands the lint the served takes" "1 1" \
    "$(grep -c -- '--served .*de.json.gz' "$scratch/lint-args") $(grep -c -- '--before' "$scratch/lint-args")"
  scratch_git "$repo" reset -q --hard HEAD~1

  # git's own stdin, with no origin/main to find a new branch's base from: said, not silently passed.
  out="$(cd "$repo" && printf 'refs/heads/x %s refs/heads/x %s\n' "$head" 0000000000000000000000000000000000000000 \
           | scripts/hooks/pre-push origin url 2>&1)"
  check "warns when origin/main is missing, instead of checking nothing in silence" "1" \
    "$(printf '%s\n' "$out" | grep -c 'origin/main')"
  # origin/main present but sharing no history with the pushed commit: the base cannot be found -- said too.
  orphan="$(scratch_git "$repo" commit-tree -m orphan "$(scratch_git "$repo" mktree </dev/null)")"
  scratch_git "$repo" update-ref refs/remotes/origin/main "$head"
  out="$(cd "$repo" && printf 'refs/heads/y %s refs/heads/y %s\n' "$orphan" 0000000000000000000000000000000000000000 \
           | scripts/hooks/pre-push origin url 2>&1)"
  scratch_git "$repo" update-ref -d refs/remotes/origin/main
  check "warns when the pushed commit shares no history with origin/main, instead of checking nothing in silence" "1" \
    "$(printf '%s\n' "$out" | grep -c 'shares no history')"
  # A TAG changes nothing main builds (the experiment/<name> tags keep dropped experiments' code): a push of refs/tags/*
  # alone runs no code check -- it once ran 3759 s of scripttests, page and sbt, and blocked on them.
  out="$(cd "$repo" && printf 'refs/tags/experiment/x %s refs/tags/experiment/x %s\n' "$head" 0000000000000000000000000000000000000000 \
           | scripts/hooks/pre-push origin url 2>&1)"; code=$?
  check "a push of tags alone checks nothing, and says so" "0 1 0" \
    "$code $(printf '%s\n' "$out" | grep -c 'tag push') $(printf '%s\n' "$out" | grep -c 'origin/main')"
  out="$(cd "$repo" && printf 'refs/tags/experiment/x %s refs/tags/experiment/x %s\nrefs/heads/x %s refs/heads/x %s\n' \
           "$head" 0000000000000000000000000000000000000000 "$head" 0000000000000000000000000000000000000000 \
           | scripts/hooks/pre-push origin url 2>&1)"
  check "...but a branch pushed beside the tag is checked as ever" "1" "$(printf '%s\n' "$out" | grep -c 'origin/main')"
else
  printf '  (shellcheck not installed — scratch-repository cases skipped)\n'
fi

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
check "PREPUSH_LIST=1 prints the selected checks and runs none" "0 driftguards nosync sbt identity 0" \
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
