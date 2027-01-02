"""WHICH CHECKS A SET OF CHANGED PATHS SELECTS (scripts/hooks/pre-push --plan; the hook's header says what each check
guards): the check names in run order, and the heavy rows the landing check adds (PREPUSH_HEAVY_ROWS=1), less the
checks that run AFTER LANDING, ON MAIN (AFTER_LANDING) unless PREPUSH_AFTER_LANDING asks for them. What the
selection reads besides the paths -- the globs the self-tests declare they read, the lint registry's files, the
allow-lists, local-tests.txt, build.sbt, a file's first line -- comes in as a `Tree`."""
from __future__ import annotations

import re
from dataclasses import dataclass
from typing import Callable, List, Sequence, Set, Tuple

import tool_catalogue_inputs
from pre_push_hook.plan import pre_push_paths as paths_of
from pre_push_hook.plan.pre_push_paths import FirstLine, matches

ORDER = ("judgements", "allowlists", "newchecks", "schedules", "driftguards", "eslint", "jsquality", "pyquality",
         "mobilequality", "configquality", "nosync", "shellgate", "estimates", "concepts", "docrefs", "drift", "snapshot", "dashboards", "metricalerts", "catalogue", "scripttests", "actionlint", "shellcheck", "sbt",
         "flipbacklog", "stampcarry", "identity", "ios")
# BACK BEFORE LANDING (the owner, 2026-12-06): identity, itidentity, itrest and eslint were moved to Main on 2026-12-03 and
# are selected again -- a week of `analyze --type check --verdict` caught 4.2 (identity), 1.3 (itidentity), 2.2 (itrest) and
# 0.2 (eslint) per 100 changes, and ~10 Main reds escaped since the move, each holding every production landing 40-60 min.
# They still run on Main too. The rest stays after landing:
# AFTER LANDING, ON MAIN (the owner, 2026-12-03, from agentctl's `analyze --type check --verdict`: 0.4-1.4 real catches per
# 100 changes, each also caught by a Main / Identity takes row -- 1.3-5.1 Main reds a week if removed, 0 silent escapes --
# and 0 catches for drift and identitydrift): never selected for a push, a landing dry run or the landing check, as the
# page tests and e2e (rest) since 2026-11-17 ("B1"). Main's rows run each after landing: snapshot / drift / actionlint -> test (heavy1)'s steps,
# driftguards -> commit rules, identitydrift -> Identity takes' takes-drift rows. PREPUSH_AFTER_LANDING="<checks>" (or
# `all`) asks for them by name, on demand: scripts/land-precheck keeps the two that cost seconds (driftguards, actionlint).
AFTER_LANDING = ("snapshot", "driftguards", "actionlint", "drift", "identitydrift")


@dataclass(frozen=True)
class Tree:
    """What the selection reads of the checkout besides the paths."""
    script_test_reads: Sequence[str]   # run-script-tests --reads
    registry_files: Set[str]           # the lint registry's named files
    allow_lists: Set[str]              # .github/allow-lists.txt's lines
    identity_tests: bool               # local-tests.txt names identity tests
    corpus_in_basic: bool              # `basic` already runs build.sbt's e2eCorpus specs
    heavy_rows: bool                   # PREPUSH_HEAVY_ROWS=1
    asked: Set[str]                    # PREPUSH_AFTER_LANDING: the AFTER_LANDING checks asked for by name
    first_line: FirstLine
    doc_named: Set[str]                # the repository paths the living docs name (pre_push_paths.mentions)
    exports_metrics: Callable[[str], bool]  # a fleet exporter: it echoes a `# TYPE kinowo_` header


# (check, patterns): a path matching one selects the check
BY_PATTERN = (
    ("jsquality", ("web/src/main/assets/js/*", "infra/version-dashboard/src/*", "test/resources/js-quality-baseline.tsv",
                   "ratchets.tsv", "scripts/ci/trailers.py",
                   "scripts/js-quality/*", "scripts/js-quality-report", "scripts/js_quality_report.py",
                   "scripts/lib/code_tools/pinned_npm_tools.py", "scripts/lib/web_templates/twirl_scripts.py", "scripts/design-rules/js_modules.py", "vendor/ratchets/*",
                   "web/src/main/twirl/*")),
    ("mobilequality", ("ios/*.swift", "android/*.kt", "android/*.kts", "test/resources/swift-quality-baseline.tsv",
                       "test/resources/kotlin-quality-baseline.tsv", "scripts/ci/file_quality_report.py", "ratchets.tsv",
                       "scripts/mobile-quality-report", "scripts/lizard-requirements.txt", "scripts/python-venv",
                       "scripts/lib/code_tools/clone_groups.py", "scripts/lib/code_tools/quality_report.py",
                       "test/resources/design-rules.tsv",
                       "vendor/ratchets/*", "scripts/design-rules/design_check.py")),
    ("configquality", ("*.nix", "*.tf", "web/src/main/twirl/*", "test/resources/nix-quality-baseline.tsv",
                       "test/resources/terraform-quality-baseline.tsv", "test/resources/twirl-quality-baseline.tsv",
                       "scripts/ci/file_quality_report.py", "ratchets.tsv", "scripts/config-quality-report",
                       "scripts/lib/code_tools/clone_groups.py", "scripts/lib/code_tools/quality_report.py",
                       "test/resources/design-rules.tsv", "vendor/ratchets/*")),
    ("nosync", ("*.scala", "*.kt", "*.kts", "*.java", "test/resources/synchronized-baseline.tsv", "scripts/ci/nosync_*",
                "scripts/nosync-report", "scripts/ci/ratchet_report_cli.py",
                "test/resources/sleep-exceptions.tsv", "test/resources/concurrency-exceptions.tsv", "scripts/design-rules/sleep_rule.py",
                "scripts/design-rules/exemptions.py")),
    ("shellgate", ("test/resources/shell-baseline.tsv", "test/resources/shell-keeps.tsv", ".github/workflows/*",
                   ".github/actions/*", "scripts/design-rules/shell_gate.py", "scripts/design-rules/shell_measure.py",
                   "scripts/design-rules/workflow_runs.py", "scripts/design-rules/exemptions.py",
                   "test/resources/design-rules.tsv")),
    ("eslint", ("web/src/main/assets/js/*.js", "web/src/page/resources/*.js", "eslint.config.js", "eslint-rules/*.js",
                "package.json", "package-lock.json", "page-tests-playwright/tests/*.ts",
                "page-tests-playwright/lint-flake-patterns*.mjs")),
    ("drift", ("common/src/main/scala/models/*", "geodata/src/main/scala/models/*",
               "geodata/src/main/resources/generated/*", "data/*", "android/app/src/main/java/pl/kinowo/model/City.kt",
               "ios/Kinowo/Models/City.swift", "scripts/ci/generated-artefacts-drift.sh")),
    ("snapshot", ("test/resources/fixtures/08-06-2026/*", "scripts/read-model-snapshot-inputs.sh")),
    ("sbt", ("*.scala", "*.java", "build.sbt", "project/*", "infra/nix/files/monitoring/grafana/dashboards/*",
             "web/src/main/assets/*", "web/src/main/twirl/*", "web/src/page/*",
             "test/resources/coupling-baseline.tsv", "test/resources/coupling-layers.tsv",
             "test/resources/coupling-exemptions.tsv", "test/resources/coupling-fanout-refs.tsv",
             "test/resources/coupling-collaborators.tsv", "test/resources/complexity-baseline.tsv",
             "test/resources/length-baseline.tsv", "test/resources/duplication-baseline.tsv", "test/resources/test-duplication-baseline.tsv", "test/resources/test-length-baseline.tsv",
             "test/resources/scala-mixed-baseline.tsv", "test/resources/scala-safety-baseline.tsv", "test/resources/scala-typed-ids-baseline.tsv", "test/resources/scala-hand-json-baseline.tsv", "test/resources/scala-value-class-baseline.tsv", "test/resources/scala-hand-release-baseline.tsv", "test/resources/scala-implicit-use-baseline.tsv", "test/resources/scala-mutable-sink-baseline.tsv", "test/resources/scala-pass-through-baseline.tsv", "test/resources/scala-object-state-baseline.tsv", "test/resources/scala-mutable-signature-baseline.tsv", "scripts/ratchets_lib/opt_in_kinds.py", "test/resources/scala-point-markers-baseline.tsv", "test/resources/scala-ports-baseline.tsv", "test/resources/scala-source-rules-baseline.tsv",
             "test/resources/scala-family-baseline.tsv", "test/resources/scala-mixed-exceptions.tsv",
             "scripts/design-rules/mixed_exceptions.py",
             "quality/baselines/*", "scripts/ci/quality_ratchet.py", "scripts/design-rules/data_tables.py",
             "scripts/design-rules/naming_lint.py", "vendor/ratchets/*",
             "scripts/design-rules/design_check.py",
             "scripts/design-rules/exemptions.py", "scripts/design-rules/coupling_exemptions.py", "scripts/design-rules/table_cli.py", "scripts/ratchets_lib/design_rules.py", "test/resources/design-rules.tsv",
             "test/resources/design-baseline.tsv", "test/resources/design-exemptions.tsv", "test/resources/design-introductions.tsv",
             "geodata/src/main/resources/generated/*", "scripts/*.sh", ".github/*.sh", ".github/*.yml",
             ".github/*.yaml", "infra/*.sh", "infra/*.yml", "infra/*.yaml")),
    ("dashboards", ("infra/nix/files/monitoring/*", "infra/test/test_dashboards.py")),
    ("metricalerts", ("infra/nix/files/monitoring/rules/*", "infra/nix/files/monitoring/grafana/alerting/*",
                      "infra/test/app-metrics-catalogue/*", "infra/test/test_metric_alert_coverage.py",
                      "infra/test/app_metrics_catalogue.py", "infra/test/app_metrics_absent.py",
                      "infra/test/promql_selectors.py", "test/resources/metrics-without-alerts.tsv",
                      "scripts/pyyaml-requirements.txt", "scripts/python-venv", "*/src/main/*etrics*")),
    ("scripttests", ("scripts/*", ".github/scripts/*", ".github/actions/*", "android/scripts/*", "ios/scripts/*",
                     "infra/bin/*", "data/*")),
    ("actionlint", (".github/workflows/*.yml", ".github/workflows/*.yaml", ".github/actions/*/action.yml",
                    ".github/actions/*/action.yaml")),
    ("ios", ("ios/*",)),
    ("judgements", ("test/resources/fixtures/identity-judgements.tsv", "test/resources/fixtures/identity-unmatched/*.tsv",
                    "test/resources/fixtures/corpus/expected-hard-clusters-*", "scripts/ci/identity_judgements*.py",
                    "scripts/ci/identity_takes*.py")),
    ("allowlists", (".github/allow-lists.txt", "scripts/ci/commit_rules*.py", "scripts/ci/commit_facts.py",
                   "scripts/ci/allow_list_rules.py", "scripts/ci/drift_guard_rules.py", "scripts/ci/retype_rules.py")),
    ("flipbacklog", ("test/resources/fixtures/identity-flip-backlog.tsv",
                     "test/resources/fixtures/identity-flips-struck.tsv", "test/resources/fixtures/drift-gate-seeds.tsv",
                     "test/resources/fixtures/drift-slices/*", "test/resources/fixtures/identity-slices/*",
                     "scripts/ci/population_walk_diff*.py")),
    ("newchecks", (".github/workflows/*", ".github/gating-checks.tsv", "scripts/ci/gating_checks*",
                   "scripts/hooks/pre-push")),
    ("stampcarry", ("test/resources/identity-stamp-carry.tsv",)),
    # THE CONCEPT DUPLICATION GATE (scripts/concept-gate): the production JS/TS of ratchets.tsv's concept-js-roots, Swift, Kotlin, its
    # baseline and table, the registry and the library measuring it; the Python it holds is a rule (RULES)
    ("concepts", (*(f"{root}/*.{ext}" for root in ("web/src/main/assets/js", "infra/version-dashboard/src") for ext in ("js", "ts", "svelte")),
                  "test/resources/concept-baseline.tsv", "test/resources/concept-exceptions.tsv", "ratchets.tsv",
                  "*/src/main/scala/*.scala", "ios/Kinowo/*.swift", "android/*.kt", "scripts/concept-gate", "vendor/ratchets/*")),
    ("estimates", ("docs/design/*.md", "scripts/ci/estimate_lint*.py", "test/resources/estimate-baseline.tsv")),
    # a living doc names no missing path: a doc itself, or a path a living doc names renamed or deleted (RULES; scripts/ci/doc_refs.py)
    ("docrefs", ("CLAUDE.md", ".claude/skills/*.md", "docs/*.md", "test/resources/doc-refs-allow.tsv",
                 "scripts/ci/doc_refs*.py", "scripts/lib/pre_push_hook/plan/pre_push_paths.py")),
    ("schedules", (".github/workflows/*", "infra/nix/files/scheduled-workflows.json",
                   "infra/nix/files/scheduled_dispatch.py")),
)
EXPORTERS = ("infra/nix/*.sh", "infra/nix/*.nix", "scripts/ci/*.py")


Rule = Callable[[str, Tree], bool]
# (check, rule): a path the rule holds for selects the check, beside BY_PATTERN
RULES: Sequence[Tuple[str, Rule]] = (
    ("sbt", lambda p, t: paths_of.read_by_lint_specs(p) or p in t.registry_files),
    ("metricalerts", lambda p, t: matches(p, EXPORTERS) and t.exports_metrics(p)),
    ("scripttests", lambda p, t: matches(p, t.script_test_reads)),
    # every file docs/tools.md is rendered from, by the catalogue's own definition of one (a hand list drifted)
    ("catalogue", lambda p, t: tool_catalogue_inputs.is_input(p, t.first_line)),
    ("allowlists", lambda p, t: p in t.allow_lists),
    ("docrefs", lambda p, t: any(p == n or p.startswith(n + "/") for n in t.doc_named)),
    ("shellcheck", lambda p, t: paths_of.is_shell_path(p, t.first_line)),
    ("concepts", lambda p, t: paths_of.is_held_python(p, t.first_line)),
    # a shell tool, or an extension-less one that may have been (a migration drops its frozen rows: a fall to record)
    ("shellgate", lambda p, _t: p.endswith((".sh", ".bash")) or paths_of.is_tool_name(p)),
    ("identity", lambda p, _t: paths_of.is_identity_path(p) or paths_of.is_identity_reach_path(p)),
    ("driftguards", lambda p, _t: paths_of.is_drift_path(p)),
)


def path_checks(path: str, tree: Tree) -> Set[str]:
    """The checks one path selects, before the whole-push rules (the identity area's tests, the Python ratchet)."""
    found = {check for check, patterns in BY_PATTERN if matches(path, patterns)}
    return found | {check for check, rule in RULES if check not in found and rule(path, tree)}


def asked_for(value: str) -> Set[str]:
    """The AFTER_LANDING checks PREPUSH_AFTER_LANDING's words ask for (`all`: every one)."""
    words = set(value.split())
    return set(AFTER_LANDING) if "all" in words else words & set(AFTER_LANDING)


def before_landing(checks: Sequence[str], asked: Set[str]) -> List[str]:
    """`checks` less those that run after landing, on Main, unless asked for."""
    return [c for c in checks if c not in AFTER_LANDING or c in asked]


def plan(changed: Sequence[str], tree: Tree) -> List[str]:
    """The checks the paths select, in run order, then the heavy rows (landing check only, with the sbt check); none
    that runs after landing unless asked for."""
    found: Set[str] = set()
    for path in changed:
        found |= path_checks(path, tree)
    if paths_of.py_quality_paths(changed, tree.first_line):
        found.add("pyquality")
    if not tree.identity_tests:
        found.discard("identity")
    found = set(before_landing(sorted(found), tree.asked))
    if "identity" in found:
        found.add("sbt")
    selected = [check for check in ORDER if check in found]
    if tree.heavy_rows and "sbt" in found:
        selected += before_landing(heavy_rows(changed, tree.corpus_in_basic), tree.asked)
    return selected


# The repo-root `test/resources` files an integration spec (or the testkit / itkit helper it calls) opens: the recorded
# fixtures tree and the retry-classification table (testkit's RetryClassificationTable). Every other file there is
# read by unit specs and the ratchet tools only -- the baselines, exemptions and rule tables (the owner, 2026-12-13:
# `itrest` was selected for design-baseline.tsv alone, 147 s of runner time a Python-only landing). A spec newly
# reading another file adds it here; pre_push_plan_test.py scans the integration sources for such a name.
IT_RESOURCES = ("test/resources/fixtures/*", "test/resources/retry-classification.json", "test/resources/rating-score.json")
IT_REST = ("*/src/main/*", "*/src/it/*", "*/src/test/*", "*/src/fixtures/*", "build.sbt", "project/*", "conf/*",
           *IT_RESOURCES)
IT_IDENTITY = ("build.sbt", "project/*", "test/resources/fixtures/*", "common/src/main/*", "base/src/main/*",
               "worker/src/main/*", "worker/src/it/scala/HardCluster*")


def reaches_identity_row(path: str) -> bool:
    return (paths_of.is_identity_path(path) or paths_of.is_identity_reach_path(path)
            or matches(path, IT_IDENTITY))


def heavy_rows(changed: Sequence[str], corpus_in_basic: bool) -> List[str]:
    """THE HEAVY ROWS the paths can move: itrest, itidentity and, with it, e2ecorpus unless `basic` runs it."""
    rows: List[str] = []
    if any(matches(p, IT_REST) for p in changed):
        rows.append("itrest")
    if any(reaches_identity_row(p) for p in changed):
        rows.append("itidentity")
        if not corpus_in_basic:
            rows.append("e2ecorpus")
    return rows


ALIAS = re.compile(r'^addCommandAlias\("e2eCorpus",.*"e2e/Test/testOnly ([^"]*)')
BASIC_E2E = re.compile(r"^basic.*sbt.* e2e/(?:Test/)?testOnly (.*)$")


def is_corpus_in_basic(build: str, local_tests: str) -> bool:
    """Whether every one of build.sbt's e2eCorpus specs is named on a `basic` e2e line (an alias it cannot read: no)."""
    specs: List[str] = []
    for line in build.splitlines():
        found = ALIAS.match(line)
        if found:
            specs = found.group(1).split()
    basic: Set[str] = set()
    for line in local_tests.splitlines():
        found = BASIC_E2E.match(line)
        if found:
            basic.update(found.group(1).split())
    return bool(specs) and all(not s.startswith("-") and s in basic for s in specs)
