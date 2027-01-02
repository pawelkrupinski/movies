#!/usr/bin/env bash
# shellcheck disable=SC2154 # the stubs' and the fixture's variables, set in pre-push-test-lib.sh
# script-test-selected-with: scripts/hooks/pre-push-area-test.sh (one spec split to run side by side: a change selecting either half runs both)
# pre-push's path selection: which checks a push's changed paths run, and that an unrelated push
# runs none of them. Run: bash scripts/hooks/pre-push-test.sh
# (one of five, run side by side: pre-push-test-lib.sh holds the shared harness and names the others; the basic and
# area tests, the drift check, hooksPath and --failure-summary are pre-push-area-test.sh's)
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/pre-push-test-lib.sh"

printf '\033[36m▸\033[0m pre-push --plan\n'

# a spec of this family run by hand, or by a caller that did not set the variable, still writes no __pycache__ into the checkout
check "the specs' shared harness stops Python writing bytecode, whatever environment it is sourced in" "True" \
  "$(env -u PYTHONDONTWRITEBYTECODE bash -c '. "$1/scripts/hooks/pre-push-test-lib.sh" > /dev/null 2>&1; python3 -c "import sys; print(sys.dont_write_bytecode)"' _ "$REPO_ROOT")"

# plan <path>... -> the selected checks, space-separated
# (less `docrefs`, which any path a living doc names selects: its cases use plan_all, pre_push_test.py holds the rule itself)
plan_all() { printf '%s\n' "$@" | "$REPO_ROOT/scripts/hooks/pre-push" --plan | tr '\n' ' ' | sed 's/ $//'; }
plan() { plan_all "$@" | tr ' ' '\n' | { grep -vx docrefs || true; } | tr '\n' ' ' | sed 's/ $//'; }

check "production JS runs ESLint, the JS/TS quality ratchet and the sbt check (no page area: the page tests run on Main, 2026-11-17)" "eslint jsquality concepts sbt" "$(plan web/src/main/assets/js/shared/city.js)"
check "a page spec's JS runs ESLint and the sbt check" "eslint sbt" "$(plan web/src/page/resources/landing/hold-picker-panes.js)"
check "the ESLint config runs ESLint" "eslint" "$(plan eslint.config.js)"
# agentctl (~/bin lib/agentctl/queuesubmit.py land_refs_supported) reads land/ ref support off this file's text at main
check "the hook names refs/heads/land/, where agentctl reads that a land/ ref push checks nothing" "1" \
  "$(grep -c 'refs/heads/land/' "$REPO_ROOT/scripts/hooks/pre-push")"
# ...and off scripts/hooks/pre-push-capabilities (its reading of the file; the literal above its fallback)
check "the capabilities file lists land-refs, one capability a line" "1" \
  "$(grep -cx 'land-refs' "$REPO_ROOT/scripts/hooks/pre-push-capabilities")"
check "a repo-local ESLint rule runs ESLint" "eslint" "$(plan eslint-rules/storage-access-in-try.js)"
check "a version-dashboard source runs the JS/TS quality ratchet and the concept gate" "jsquality concepts" "$(plan infra/version-dashboard/src/server.ts)"
check "...and so do its baseline and the measure" "jsquality" "$(plan test/resources/js-quality-baseline.tsv)"
check "a Python self-test selects no Python quality ratchet: it is reported, never held" "" "$(plan scripts/ci/x_test.py | tr ' ' '\n' | grep -x pyquality)"
check "a Python tool runs the Python quality ratchet" "pyquality" "$(plan scripts/ci/order_compare.py | tr ' ' '\n' | grep -x pyquality)"
check "...and so do its baseline, the measure and the pyright config" "pyquality|pyquality|pyquality" \
  "$(plan test/resources/py-quality-baseline.tsv)|$(plan scripts/ratchets_lib/migrated.py | tr ' ' '\n' | grep -x pyquality)|$(plan pyrightconfig.json)"
check "...an extension-less tool by its python shebang, a bash one never" "pyquality|" \
  "$(plan scripts/agent-procs | tr ' ' '\n' | grep -x pyquality)|$(plan scripts/ci-status | tr ' ' '\n' | grep -x pyquality)"
check "a version-dashboard test is reported, not gated: no check" "" "$(plan infra/version-dashboard/test/mobile-project.test.ts)"
check "a page spec's JS is not gated by the JS/TS quality ratchet" "eslint sbt" "$(plan web/src/page/resources/listing/grid.js)"
check "--js-quality-plan keeps the production JS/TS alone" "web/src/main/assets/js/i18n.js infra/version-dashboard/src/shared/exec.ts" \
  "$(printf '%s\n' web/src/main/assets/js/i18n.js page-tests-playwright/tests/a.spec.ts infra/version-dashboard/src/shared/exec.ts \
     infra/version-dashboard/test/a.test.ts | "$REPO_ROOT/scripts/hooks/pre-push" --js-quality-plan | tr '\n' ' ' | sed 's/ $//')"
# ...and the sbt check: CinemaRosterAuditSpec reads data/pl/venues.json (its lint-registry row names the file)
check "a roster source runs the generated-artefact drift check, the roster generators' self-tests, and its reader spec" "drift scripttests sbt" "$(plan data/pl/venues.json)"
check "a model file runs the drift check AND the sbt lints, and the identity area (narrowed to the specs reading it)" "nosync concepts drift sbt identity" "$(plan common/src/main/scala/models/Cinema.scala)"
check "a generated geodata table runs the drift check AND the sbt lints" "nosync concepts drift sbt" "$(plan geodata/src/main/scala/models/VenueTowns.scala)"
check "...and so does a generated table resource" "drift sbt" "$(plan geodata/src/main/resources/generated/venue-towns.tsv)"
check "the iOS City list runs the Swift ratchet, the drift check and the iOS compile" "mobilequality concepts drift ios" "$(plan ios/Kinowo/Models/City.swift)"
check "a recorded fixture runs the snapshot stamp check" "snapshot" \
  "$(plan test/resources/fixtures/08-06-2026/www.bilety24.pl/kino/organizator/x)"
check "any Scala source runs the sbt lints" "nosync concepts sbt" "$(plan web/src/main/scala/controllers/Foo.scala)"
# what a repo-reading self-test declares it reads (run-script-tests' READS) runs the self-tests, which select it: a spec
# for lint-registry-test.sh, a .py anywhere for python_floor_lint_test.py, a workflow for the workflow lints (#259-263)
check "a Scala spec runs the self-tests reading every spec, and the sbt lints" "nosync scripttests sbt" "$(plan web/src/test/scala/tools/FooSpec.scala)"
check "a Python file outside the script roots runs the self-tests reading every .py" "catalogue scripttests" "$(plan tools/devpanel/x.py)"
check "an alerting rule file runs the dashboard tests and the metric-alert lint" "dashboards metricalerts" \
  "$(plan infra/nix/files/monitoring/rules/k3s.rules)"
check "the metric catalogue (a new registration) runs the metric-alert lint" "metricalerts" \
  "$(plan infra/test/app-metrics-catalogue/worker.json)"
check "...and so does its exemptions file" "metricalerts" "$(plan test/resources/metrics-without-alerts.tsv)"
check "a metrics source runs the metric-alert lint and the sbt lints" "nosync concepts metricalerts sbt" \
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
check "...but not a Python tool with no extension (the Python quality ratchet does; the shell gate sees a migration drop its rows)" "pyquality shellgate concepts catalogue scripttests sbt" "$(plan scripts/identity-ratchet-report)"
check "the gating-checks registry runs its lint, and the lint specs" "newchecks sbt" "$(plan .github/gating-checks.tsv)"
# THE HEAVY ROWS: Main's integration-test rows and e2e (corpus), in the landing check only (PREPUSH_HEAVY_ROWS=1); e2e (rest)
# runs after landing, on Main (the owner, 2026-11-17, "B1")
heavy() { printf '%s\n' "$@" | PREPUSH_HEAVY_ROWS=1 "$REPO_ROOT/scripts/hooks/pre-push" --plan | grep -xE 'itrest|itidentity|e2ecorpus|e2e' | tr '\n' ' ' | sed 's/ $//'; }
check "THE HEAVY ROWS: none without PREPUSH_HEAVY_ROWS (the laptop's push)" "driftguards nosync concepts sbt" "$(plan worker/src/main/scala/services/movies/A.scala)"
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
check "the hook itself (Python now) runs the Python ratchet and the self-tests, its own among them" "newchecks pyquality shellgate concepts catalogue scripttests sbt" "$(plan scripts/hooks/pre-push)"
check "the hooks-path helper and install-hooks.sh, both exercised here, run the self-tests" "shellgate catalogue scripttests shellcheck sbt shellgate catalogue scripttests shellcheck sbt" \
  "$(plan scripts/hooks-path.sh) $(plan scripts/install-hooks.sh)"
check "an iOS view runs the Swift ratchet and the iOS compile check" "mobilequality concepts ios" "$(plan ios/Kinowo/Views/FilmCard.swift)"
check "an Android-only change runs only the Kotlin ratchet" "mobilequality nosync concepts" "$(plan android/app/src/main/java/pl/kinowo/ui/X.kt)"
check "a mobile or fleet script runs the shell gate and the self-tests" "shellgate catalogue scripttests shellcheck|shellgate catalogue scripttests shellcheck ios|shellgate scripttests" \
  "$(plan android/scripts/store-graphics.sh)|$(plan ios/scripts/x.sh)|$(plan infra/bin/x)"
check "the Swift and Kotlin ratchets' baselines and measure run them" "mobilequality|mobilequality|mobilequality" \
  "$(plan test/resources/swift-quality-baseline.tsv)|$(plan test/resources/kotlin-quality-baseline.tsv)|$(plan scripts/ci/file_quality_report.py | tr ' ' '\n' | grep -x mobilequality)"
check "the shell gate's baseline and keeps run it" "shellgate|shellgate" \
  "$(plan test/resources/shell-baseline.tsv)|$(plan test/resources/shell-keeps.tsv)"
check "a roster generator runs the drift check and its self-tests" "drift catalogue scripttests" "$(plan data/uk/scripts/build_pages.py)"
check "a Nix file and a Terraform file run the declarative-config ratchet" "configquality|configquality" \
  "$(plan infra/nix/modules/fleet/default.nix)|$(plan infra/terraform/outputs.tf)"
check "the config ratchet's baselines and measure run it" "configquality|configquality" \
  "$(plan test/resources/nix-quality-baseline.tsv)|$(plan scripts/ci/file_quality_report.py | tr ' ' '\n' | grep -x configquality)"
check "a design doc runs the checkable-estimates ratchet and the doc-refs guard" "estimates docrefs" "$(plan_all docs/design/x.md)"
check "CLAUDE.md, a skill and a deleted tool run the doc-refs guard" "docrefs|docrefs|docrefs" "$(plan_all CLAUDE.md | tr ' ' '\n' | grep -x docrefs)|$(plan_all .claude/skills/a/SKILL.md | tr ' ' '\n' | grep -x docrefs)|$(plan_all test/resources/doc-refs-allow.tsv)"
check "a top-level README runs nothing" "" "$(plan README.md)"
check "checks come out once each, in run order" "newchecks schedules driftguards eslint jsquality nosync shellgate concepts snapshot catalogue scripttests actionlint shellcheck sbt" \
  "$(plan web/src/main/assets/js/a.js build.sbt scripts/x.sh .github/workflows/a.yml worker/src/main/scala/A.scala test/resources/fixtures/08-06-2026/y)"

check "the drift check's Python modules run the drift guards" "driftguards" \
  "$(plan scripts/ci/identity_drift_check_replay.py | tr ' ' '\n' | grep -x driftguards)"
check "a judgements change runs the judgements lint, and the identity area's tests" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/identity-judgements.tsv)"
check "an expected match runs them" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/identity-unmatched/expected-matches.tsv)"
check "a hard-cluster expectation runs it, and the identity area (the hard-cluster ratchet reads it)" "judgements driftguards sbt identity" "$(plan test/resources/fixtures/corpus/expected-hard-clusters-pl.txt)"

# THE AREAS (the owner, 2026-10-26: no pre-merge CI; the basic tests, plus an area's own local tests when it is touched).
check "the resolver runs the identity area's tests" "driftguards nosync concepts sbt identity" "$(plan identity/src/main/scala/services/identity/Resolver.scala)"
check "a worker identity adapter runs them" "driftguards nosync concepts sbt identity" "$(plan worker/src/main/scala/services/tmdb/Adapter.scala)"
check "a title rule runs them" "driftguards sbt identity|driftguards nosync concepts sbt identity" \
  "$(plan common/src/main/resources/title-rules.tsv)|$(plan common/src/main/scala/services/titles/rules/Rule.scala)"
check "the title normalizer runs them (it applies the title rules: Main #2266, a dropped venue row a scraper spec caught)" \
  "driftguards nosync concepts sbt identity" "$(plan common/src/main/scala/services/titles/TitleNormalizer.scala)"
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
check "an identity and a page change run the identity area alone" "driftguards eslint jsquality nosync concepts sbt identity" \
  "$(plan identity/src/main/scala/services/identity/R.scala web/src/main/assets/js/a.js)"
check "a web controller is neither area: the basic sbt check only" "nosync concepts sbt" "$(plan web/src/main/scala/controllers/MovieController.scala)"
check "a worker source outside identity is neither area (the drift guards: a drift fix may be worker code)" "driftguards nosync concepts sbt" "$(plan worker/src/main/scala/services/movies/A.scala)"
check "docs run only the doc-refs guard, no area" "docrefs" "$(plan_all docs/landing-process.md docs/design/x.txt)"
check "the lint itself runs it, the judgements' reader and the take files'" "judgements pyquality concepts catalogue scripttests sbt judgements pyquality concepts catalogue scripttests sbt judgements pyquality concepts catalogue scripttests sbt" \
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
check "a common model the identity area runs (no drift guards)" "nosync concepts drift sbt identity" "$(plan common/src/main/scala/models/FilmId.scala)"
check "...a common tool and a common Java source too" "nosync concepts sbt identity|nosync sbt identity" \
  "$(plan common/src/main/scala/tools/CacheKey.scala)|$(plan common/src/main/java/tools/A.java)"
check "...and the testkit's generic helpers, MutableClock and SpecClock" "nosync concepts sbt identity|nosync concepts sbt identity" \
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
  "quality/baselines/measure-rules.tsv project/Dependencies.scala test/resources/complexity-baseline.tsv test/resources/length-baseline.tsv test/resources/duplication-baseline.tsv quality/baselines/quality-data-tables.tsv scripts/ci/quality_ratchet.py scripts/design-rules/naming_lint.py" \
  "$(qualities quality/baselines/measure-rules.tsv project/Dependencies.scala test/resources/complexity-baseline.tsv test/resources/length-baseline.tsv test/resources/duplication-baseline.tsv quality/baselines/quality-data-tables.tsv scripts/ci/quality_ratchet.py scripts/design-rules/naming_lint.py)"
check "...and so does every Scala test source and kit (their clone groups are held: the test-duplication ratchet, 2026-12-09)" \
  "worker/src/test/scala/A.scala testkit/src/main/scala/A.scala" "$(qualities worker/src/test/scala/A.scala testkit/src/main/scala/A.scala)"
check "...and so does every other Scala source: a tool's, a fixture's, the build's (the list idioms, 2026-12-13, read them all)" \
  "e2e/src/main/scala/A.scala repochecks/src/fixtures/scala/A.scala project/StampCarry.scala" \
  "$(qualities e2e/src/main/scala/A.scala repochecks/src/fixtures/scala/A.scala project/StampCarry.scala)"
check "...but no template, Java source or script does" "" \
  "$(qualities web/src/main/java/A.java web/src/main/twirl/a.scala.html project/build.properties scripts/x.sh)"
# what the ratchet reads, exactly: the measure is the vendored library's (vendor/ratchets/jvm), judged with the quality step
check "...the vendored library's measure too" "vendor/ratchets/jvm/src/main/scala/ratchets/quality/MethodMeasures.scala" "$(qualities vendor/ratchets/jvm/src/main/scala/ratchets/quality/MethodMeasures.scala)"
check "a quality baseline alone runs the sbt check (where the quality step rides)" "sbt" "$(plan test/resources/complexity-baseline.tsv)"
check "...and so does the data-table declaration (quality/baselines)" "sbt" "$(plan quality/baselines/quality-data-tables.tsv)"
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
check "a common spec compiles common's tests and its It config, an identity spec identity's (Test and It), a base spec base's" \
  "common/Test/compile common/It/compile|identity/Test/compile identity/It/compile|base/Test/compile" \
  "$(compiles common/src/test/scala/ASpec.scala)|$(compiles identity/src/test/scala/ASpec.scala)|$(compiles base/src/test/scala/ASpec.scala)"
check "a web spec compiles web's Test and the It and Page configs extending it; a page spec Page alone" \
  "web/Test/compile web/It/compile web/Page/compile|web/Page/compile" \
  "$(compiles web/src/test/scala/ASpec.scala)|$(compiles web/src/page/scala/ASpec.scala)"
check "...and a common spec beside a common source adds nothing to the source's plan" "$(compiles common/src/main/scala/A.scala)" \
  "$(compiles common/src/main/scala/A.scala common/src/test/scala/ASpec.scala)"
# (worker's and web's It also build on common's It: a common it/ spec compiles both, TEST_TREES says so)
check "the build has no module depending on another's tests but the worker's It on repochecks' (the narrowing's premise)" \
  'repochecks % "test->fixtures;it->test;it->fixtures")' \
  "$(sed 's/common % "compile->compile;it->it", //' "$REPO_ROOT/build.sbt" | grep -E '%[^%]*"[^"]*->(test|it|page)\b' | grep -v '^ *//' | sed 's/^ *//; s/.*\(repochecks %\)/\1/')"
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
  "common/Test/compile common/It/compile identity/Test/compile identity/It/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles common/src/main/scala/A.scala)"
check "a geodata table adapter compiles what common does, every module over it" \
  "common/Test/compile common/It/compile identity/Test/compile identity/It/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles geodata/src/main/scala/models/UsRosterData.scala)"
check "the build compiles every module's test configs" \
  "common/Test/compile common/It/compile identity/Test/compile identity/It/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
  "$(compiles build.sbt)"
check "an identity source compiles identity and every module built on it" \
  "identity/Test/compile identity/It/compile testkit/Test/compile scrapers/Test/compile repochecks/Test/compile worker/Test/compile worker/It/compile web/Test/compile web/It/compile web/Page/compile e2e/Test/compile" \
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
check "an iOS-only push selects no sbt check" "mobilequality concepts ios" "$(plan ios/Kinowo/Views/A.swift)"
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
  "$("$REPO_ROOT/scripts/hooks/pre-push" --unit-universe | tr '\n' '|' | sed 's/|$//' | sed 's/testOnly \* .*-services[.]identity[.]IdentitySliceCasesSpec.*/testOnly * -services.identity.IdentitySliceCasesSpec/')"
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
check "with no local-tests.txt beside the hook, no area is selected" "driftguards nosync concepts sbt" \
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
    KINOWO_CACHE_VOLUME="$scratch/no-cache-volume" KINOWO_SBT_WARM_KEEPER_POLL=0.2 KINOWO_SBT_WARM_KEEPER_GRACE_SECONDS=1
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

spec_summary
