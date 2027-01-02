#!/usr/bin/env python3
"""THE PRE-PUSH HOOK'S SELECTION, black-box (scripts/hooks/pre-push's plan modes): which checks a list of changed paths
selects (`--plan`), which test configs it compiles (`--compile-plan`), the ratchets' paths (`--coupling-plan`,
`--quality-plan`, `--js-quality-plan`, `--py-quality-plan`), what moves takes (`--identity-change`), the unit tests and
their universe (`--unit-plan`, `--unit-universe`, `--source-lints`), the lint registry's rows (`--lint-plan`,
`--per-file-lints`), the script self-tests (`--script-test-plan`) and a failed run's summary (`--failure-summary`).
agentctl's land queue and MINIMAL RECHECKS read these lines; the hook's own run reads the same selection. Hermetic: a
scratch checkout with the fixture's tables (pre_push_fixture.py). Passed unchanged on the shell hook and on the Python
one (the migration's equivalence proof, /Users/pawel/Documents/shell-to-python-migration.md section 10)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Mapping, Optional

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
import pre_push  # noqa: E402
from pre_push_fixture import FILES, HOOK, PlanCase, lines, template_checkout  # noqa: E402

ALL_COMPILES = ["common/Test/compile", "common/It/compile", "identity/Test/compile", "identity/It/compile", "testkit/Test/compile", "scrapers/Test/compile",
                "repochecks/Test/compile", "worker/Test/compile", "worker/It/compile", "web/Test/compile",
                "web/It/compile", "web/Page/compile", "e2e/Test/compile"]
WORKER_REST = "worker/testOnly * -services.identity.* -scripts.* -tools.* -services.movies.HeavyRestSpec"


class TemplateTest(PlanCase):
    """The scratch checkout is made once a process; a case writes to its own copy."""

    def test_a_case_starts_from_a_copy_of_the_one_made_checkout(self) -> None:
        template = template_checkout()
        self.assertEqual(template, template_checkout())
        self.assertNotEqual(template, self.checkout)
        self.assertEqual(self.git(template, "rev-parse", "HEAD"), self.git(self.checkout, "rev-parse", "HEAD~1"))


class PlanTest(PlanCase):
    """`--plan`: the checks, one a line, in run order."""

    def assertPlans(self, expected: List[str], paths: List[str], env: Optional[Mapping[str, Optional[str]]] = None) -> None:
        self.assertEqual(expected, self.plan("--plan", paths, env), paths)

    def test_nothing_changed_selects_nothing(self):
        self.assertPlans([], [])
        self.assertPlans([], ["README"])
        self.assertPlans(["docrefs"], ["docs/x.md"])  # a doc may name a missing path

    def test_the_retired_legacy_switch_runs_the_hook_itself(self):
        legacy = f"{self.checkout}/scripts/hooks/pre-push.sh-legacy"  # retired 2026-11-28 with KINOWO_PRE_PUSH_LEGACY
        if os.path.exists(legacy):
            os.remove(legacy)
        self.assertPlans(["eslint", "jsquality", "concepts", "sbt"], ["web/src/main/assets/js/a.js"], {"KINOWO_PRE_PUSH_LEGACY": "1"})

    def test_a_vendored_library_measure_selects_every_gate_it_measures(self):
        # 2026-12-23: the v0.38.0 bump changed vendor/ratchets/python/ratchets/py_functions.py (the Python cognitive
        # measure) and the hook ran no pyquality; the vendored file_quality engine likewise selected no configquality
        plan = self.plan("--plan", ["vendor/ratchets/python/ratchets/py_functions.py"])
        self.assertIn("pyquality", plan)
        self.assertIn("configquality", plan)

    def test_the_concept_gate_reads_the_held_python_and_the_production_js_and_scala(self):
        # the owner, 2026-12-23: concept duplication ratcheted (scripts/concept-gate); a self-test or a page test is not read
        for path in ["scripts/x.py", "scripts/a-python-tool", "infra/bin/x.py", "web/src/main/assets/js/a.js",
                     "infra/version-dashboard/src/a.ts", "test/resources/concept-baseline.tsv", "worker/src/main/scala/services/A.scala",
                     "test/resources/concept-exceptions.tsv", "scripts/concept-gate", "vendor/ratchets/python/ratchets/concept_gate.py"]:
            self.assertIn("concepts", self.plan("--plan", [path]), path)
        for path in ["scripts/x_test.py", "scripts/a-tool", "page-tests-playwright/tests/a.ts", "docs/README.md"]:
            self.assertNotIn("concepts", self.plan("--plan", [path]), path)

    def test_the_browser_assets(self):
        self.assertPlans(["eslint", "jsquality", "concepts", "sbt"], ["web/src/main/assets/js/a.js"])
        self.assertPlans(["eslint"], ["page-tests-playwright/tests/a.ts"])
        self.assertPlans(["eslint"], ["package.json"])
        self.assertPlans(["jsquality", "concepts"], ["infra/version-dashboard/src/a.ts"])
        self.assertPlans(["jsquality", "configquality", "sbt"], ["web/src/main/twirl/a.scala.html"])  # its script, its markup

    def test_the_shell_tools_by_shebang(self):
        # the shell gate reads every extension-less tool: a shell one, or one migrated from shell (its rows gone)
        self.assertPlans(["shellgate", "catalogue", "scripttests", "shellcheck", "sbt"], ["scripts/a-tool"])
        self.assertPlans(["pyquality", "shellgate", "concepts", "catalogue", "scripttests", "sbt"], ["scripts/a-python-tool"])
        self.assertPlans(["shellgate", "scripttests", "sbt"], ["scripts/a-data-file"])
        self.assertPlans(["pyquality", "concepts", "catalogue", "scripttests", "sbt"], ["scripts/x.py"])
        self.assertPlans(["scripttests", "sbt"], ["scripts/x_test.py"])  # a self-test is reported, never held

    def test_python_tools_outside_scripts(self):
        self.assertPlans(["pyquality", "concepts", "catalogue", "scripttests"], ["infra/bin/x.py"])
        self.assertPlans(["pyquality"], ["pyrightconfig.json"])

    def test_the_workflows(self):
        self.assertPlans(["newchecks", "schedules", "shellgate", "catalogue", "actionlint", "sbt"], [".github/workflows/x.yml"])
        self.assertPlans(["shellgate", "catalogue", "scripttests", "actionlint", "sbt"], [".github/actions/a/action.yml"])
        self.assertPlans(["newchecks", "sbt"], [".github/gating-checks.tsv"])
        self.assertPlans(["schedules"], ["infra/nix/files/scheduled-workflows.json"])

    def test_the_hook_itself(self):
        self.assertPlans(["newchecks", "pyquality", "shellgate", "concepts", "catalogue", "scripttests", "sbt"], ["scripts/hooks/pre-push"])

    def test_a_registry_file_alone_runs_the_sbt_check(self):
        self.assertPlans(["sbt"], ["Dockerfile"])
        # a pattern row selects its spec only when the check runs anyway
        self.assertPlans(["docrefs"], ["docs/a.md"])

    def test_the_identity_area(self):
        self.assertPlans(["driftguards", "nosync", "concepts", "sbt", "identity"], ["identity/src/main/scala/A.scala"])
        self.assertPlans(["judgements", "driftguards", "sbt", "identity"],
                         ["test/resources/fixtures/identity-judgements.tsv"])
        # what the identity specs read by class alone: the area, no drift guards
        self.assertPlans(["nosync", "concepts", "sbt", "identity"], ["testkit/src/main/scala/A.scala"])
        self.assertPlans(["nosync", "concepts", "drift", "sbt", "identity"], ["common/src/main/scala/models/Film.scala"])
        self.assertPlans(["driftguards", "nosync", "concepts", "sbt"], ["worker/src/main/scala/A.scala"])

    def test_the_identity_fixtures(self):
        self.assertPlans(["driftguards", "sbt", "flipbacklog", "identity"], ["test/resources/fixtures/drift-slices/a/b.tsv"])
        self.assertPlans(["flipbacklog"], ["test/resources/fixtures/drift-gate-seeds.tsv"])
        self.assertPlans(["stampcarry"], ["test/resources/identity-stamp-carry.tsv"])

    def test_any_jvm_source_or_the_synchronized_baseline_runs_the_nosync_ratchet(self) -> None:
        self.assertPlans(["nosync"], ["test/resources/synchronized-baseline.tsv"])
        self.assertIn("nosync", self.plan("--plan", ["worker/src/test/scala/A.scala"]))
        self.assertNotIn("nosync", self.plan("--plan", ["docs/README.md"]))

    def test_the_generated_rosters_and_the_snapshot(self):
        self.assertPlans(["mobilequality", "nosync", "concepts", "drift"], ["android/app/src/main/java/pl/kinowo/model/City.kt"])
        self.assertPlans(["drift", "scripttests"], ["data/x.tsv"])
        self.assertPlans(["snapshot"], ["test/resources/fixtures/08-06-2026/a.json"])

    def test_the_monitoring(self):
        self.assertPlans(["dashboards", "sbt"], ["infra/nix/files/monitoring/grafana/dashboards/a.json"])
        self.assertPlans(["dashboards", "metricalerts"], ["infra/nix/files/monitoring/rules/a.rules"])
        self.assertPlans(["shellgate", "metricalerts", "catalogue", "shellcheck", "sbt"], ["infra/nix/files/exporter.sh"])
        self.assertPlans(["shellgate", "catalogue", "shellcheck", "sbt"], ["infra/nix/files/quiet.sh"])

    def test_the_tool_catalogue_by_what_it_is_rendered_from(self):
        # docs/tools.md went stale on main twice (2026-11-29): the check follows the catalogue's own inputs, not a list
        for path in ["docs/tools.md", "scripts/tool-catalogue/migration-classes.tsv", "scripts/tool-catalogue/agentctl-callers.txt",
                     ".claude/skills/agent-ops/SKILL.md", "CLAUDE.md", "data/uk/scripts/refresh.sh", "infra/test/x.py",
                     "tools/x.sh", "scripts/a-tool"]:
            self.assertIn("catalogue", self.plan("--plan", [path]), path)
        for path in ["docs/README.md", "scripts/x_test.py", "scripts/a-data-file", "scripts/hooks/lint-registry.tsv"]:
            self.assertNotIn("catalogue", self.plan("--plan", [path]), path)

    def test_ios(self):
        self.assertPlans(["mobilequality", "concepts", "ios"], ["ios/Kinowo/A.swift"])

    def test_the_allow_lists(self):
        self.assertPlans(["allowlists", "sbt"], [".github/allow-lists.txt"])

    def test_the_commit_rules_modules_run_the_allow_lists_check(self):
        for module in ("commit_facts", "allow_list_rules", "drift_guard_rules", "retype_rules"):
            self.assertIn("allowlists", self.plan("--plan", [f"scripts/ci/{module}.py"], None), module)

    def test_a_path_a_living_doc_names_runs_the_doc_refs_check(self):
        # the fixture's CLAUDE.md names scripts/documented-tool: deleting or renaming it strands the doc; a path no doc names selects nothing
        self.assertIn("docrefs", self.plan("--plan", ["scripts/documented-tool"], None))
        self.assertNotIn("docrefs", self.plan("--plan", ["scripts/no-doc-names-this-tool"], None))

    def test_a_declared_read_runs_the_script_tests(self):
        self.assertPlans(["docrefs", "scripttests"], ["docs/read-by-a-test.md"])

    def test_several_paths_select_each_check_once_in_run_order(self):
        self.assertPlans(["judgements", "newchecks", "schedules", "driftguards", "eslint", "jsquality", "mobilequality",
                          "shellgate", "concepts", "catalogue", "scripttests", "actionlint", "shellcheck", "sbt", "identity", "ios"],
                         ["ios/A.swift", "web/src/main/assets/js/a.js", "scripts/a-tool", ".github/workflows/x.yml",
                          "test/resources/fixtures/identity-judgements.tsv"])

    def test_the_heavy_rows_only_in_the_landing_check(self):
        heavy = {"PREPUSH_HEAVY_ROWS": "1"}
        self.assertPlans(["nosync", "concepts", "sbt", "itrest"], ["web/src/main/scala/A.scala"], heavy)
        # e2e (corpus) rides `basic` here: build.sbt's e2eCorpus specs are all on a basic line
        self.assertPlans(["driftguards", "nosync", "concepts", "sbt", "identity", "itrest", "itidentity"],
                         ["identity/src/main/scala/A.scala"], heavy)
        self.assertPlans(["driftguards", "nosync", "concepts", "sbt", "itrest", "itidentity"], ["worker/src/main/scala/A.scala"], heavy)
        self.assertPlans(["newchecks", "schedules", "shellgate", "catalogue", "actionlint", "sbt"], [".github/workflows/x.yml"], heavy)
        self.assertPlans(["nosync", "concepts", "sbt"], ["web/src/main/scala/A.scala"])


class AfterLandingTest(PlanCase):
    """AFTER LANDING, ON MAIN (the owner, 2026-12-03; identity, itidentity, itrest and eslint came BACK before landing on
    2026-12-06): the snapshot stamp, the drift guards, actionlint, the roster drift and the identity drift check are never
    selected unless PREPUSH_AFTER_LANDING asks for them -- Main's rows run each after landing. The other cases ask for all
    of them (pre_push_fixture.ASK_ALL)."""
    DEFAULT = {"PREPUSH_AFTER_LANDING": None}

    def test_the_four_checks_back_before_landing_are_planned_by_default(self):
        heavy = {**self.DEFAULT, "PREPUSH_HEAVY_ROWS": "1"}
        # an identity-path change plans the identity area and the identity integration row
        self.assertEqual(["nosync", "concepts", "sbt", "identity", "itrest", "itidentity"],
                         self.plan("--plan", ["identity/src/main/scala/A.scala"], heavy))
        # an `*/src/it/` change and a change across the MovieService / MovieRepository / MovieCache seam plan itrest
        self.assertIn("itrest", self.plan("--plan", ["worker/src/it/scala/A.scala"], heavy))
        self.assertIn("itrest", self.plan("--plan", ["worker/src/main/scala/services/movies/MovieService.scala"], heavy))
        # a web JS change plans eslint
        self.assertEqual(["eslint", "jsquality", "concepts", "sbt"], self.plan("--plan", ["web/src/main/assets/js/a.js"], self.DEFAULT))

    def test_the_rest_stays_with_main(self):
        # drift tooling and the other after-landing checks are still left to Main
        self.assertEqual(["sbt"], self.plan("--plan", ["scripts/ci/generated-artefacts-drift.sh"], self.DEFAULT)[-1:])
        self.assertNotIn("drift", self.plan("--plan", ["scripts/ci/generated-artefacts-drift.sh", "data/a.json"], self.DEFAULT))
        self.assertNotIn("snapshot", self.plan("--plan", ["test/resources/fixtures/08-06-2026/a.json"], self.DEFAULT))
        self.assertNotIn("actionlint", self.plan("--plan", [".github/workflows/x.yml"], self.DEFAULT))
        self.assertNotIn("driftguards", self.plan("--plan", ["worker/src/main/scala/A.scala"], self.DEFAULT))
        self.assertEqual(["mobilequality", "nosync", "concepts"],
                         self.plan("--plan", ["android/app/src/main/java/pl/kinowo/model/City.kt"], self.DEFAULT))

    def test_an_identity_fixture_brings_the_area_and_sbt(self):
        self.assertEqual(["sbt", "flipbacklog", "identity"],
                         self.plan("--plan", ["test/resources/fixtures/identity-slices/a/b.tsv"], self.DEFAULT))

    def test_the_after_landing_checks_asked_for_by_name(self):
        asked = {"PREPUSH_AFTER_LANDING": "drift snapshot", "PREPUSH_HEAVY_ROWS": "1"}
        self.assertIn("drift", self.plan("--plan", ["data/a.json"], asked))
        self.assertEqual(["eslint"], self.plan("--plan", ["package.json"], {"PREPUSH_AFTER_LANDING": "eslint nonsense"}))


class CorpusOutsideBasicTest(PlanCase):
    """With `basic` not running build.sbt's e2eCorpus specs, the identity row brings e2e (corpus)."""
    EXTRA = {"scripts/hooks/local-tests.txt": "basic sbt Test/compile\nidentity sbt worker/testOnly services.identity.*\n"}

    def test_the_identity_row_brings_the_corpus_replay(self):
        self.assertEqual(["driftguards", "nosync", "concepts", "sbt", "identity", "itrest", "itidentity", "e2ecorpus"],
                         self.plan("--plan", ["identity/src/main/scala/A.scala"], {"PREPUSH_HEAVY_ROWS": "1"}))


class NoIdentityTestsTest(PlanCase):
    """An area runs only when local-tests.txt names tests for it."""
    EXTRA = {"scripts/hooks/local-tests.txt": "basic sbt Test/compile\n"}

    def test_no_identity_lines_no_identity_area(self):
        self.assertEqual(["nosync", "concepts", "sbt"], self.plan("--plan", ["testkit/src/main/scala/A.scala"]))
        self.assertEqual(["driftguards", "nosync", "concepts", "sbt"], self.plan("--plan", ["identity/src/main/scala/A.scala"]))


class CompilePlanTest(PlanCase):
    """`--compile-plan`: the test configs a change compiles, its module's and every dependent's, in order."""

    def test_the_build_compiles_everything(self):
        self.assertEqual(ALL_COMPILES, self.plan("--compile-plan", ["build.sbt"]))
        self.assertEqual(ALL_COMPILES, self.plan("--compile-plan", ["common/src/main/scala/A.scala"]))

    def test_down_the_chain(self):
        self.assertEqual(ALL_COMPILES[4:], self.plan("--compile-plan", ["testkit/src/main/scala/A.scala"]))
        self.assertEqual(["scrapers/Test/compile", "worker/Test/compile", "worker/It/compile", "e2e/Test/compile"],
                         self.plan("--compile-plan", ["scrapers/src/main/scala/A.scala"]))
        self.assertEqual(["worker/Test/compile", "worker/It/compile", "e2e/Test/compile"],
                         self.plan("--compile-plan", ["worker/src/main/scala/A.scala"]))
        self.assertEqual(["web/Test/compile", "web/It/compile", "web/Page/compile", "e2e/Test/compile"],
                         self.plan("--compile-plan", ["web/src/main/scala/A.scala"]))
        self.assertEqual(["worker/Test/compile", "worker/It/compile", "web/Test/compile", "web/It/compile",
                          "web/Page/compile", "e2e/Test/compile"],
                         self.plan("--compile-plan", ["worker/src/fixtures/scala/A.scala"]))
        self.assertEqual(["repochecks/Test/compile", "worker/Test/compile", "worker/It/compile", "e2e/Test/compile"],
                         self.plan("--compile-plan", ["repochecks/src/fixtures/A.scala"]))

    def test_a_test_tree_is_its_modules_alone(self):
        self.assertEqual(["web/Test/compile", "web/It/compile", "web/Page/compile"],
                         self.plan("--compile-plan", ["web/src/test/scala/ASpec.scala"]))
        self.assertEqual(["web/It/compile"], self.plan("--compile-plan", ["web/src/it/scala/ASpec.scala"]))
        self.assertEqual(["web/Page/compile"], self.plan("--compile-plan", ["web/src/page/scala/ASpec.scala"]))
        self.assertEqual(["worker/It/compile"], self.plan("--compile-plan", ["worker/src/it/scala/ASpec.scala"]))
        self.assertEqual(["worker/It/compile", "worker/Test/compile"],
                         self.plan("--compile-plan", ["worker/src/test/scala/ASpec.scala"]))
        self.assertEqual(["repochecks/Test/compile", "worker/It/compile"],
                         self.plan("--compile-plan", ["repochecks/src/test/scala/ASpec.scala"]))
        self.assertEqual(["http/Test/compile"], self.plan("--compile-plan", ["http/src/test/scala/ASpec.scala"]))
        self.assertEqual(["common/Test/compile", "common/It/compile"], self.plan("--compile-plan", ["common/src/test/scala/ASpec.scala"]))
        self.assertEqual(["common/It/compile", "worker/It/compile", "web/It/compile"],
                         self.plan("--compile-plan", ["common/src/it/scala/ASpec.scala"]))
        self.assertEqual(["identity/Test/compile", "identity/It/compile"], self.plan("--compile-plan", ["identity/src/test/scala/ASpec.scala"]))

    def test_a_module_already_compiled_is_not_named_twice(self):
        self.assertEqual(ALL_COMPILES, self.plan("--compile-plan", ["build.sbt", "web/src/test/scala/ASpec.scala",
                                                                    "common/src/test/scala/ASpec.scala"]))

    def test_nothing_compiled_for_non_code(self):
        self.assertEqual([], self.plan("--compile-plan", ["docs/a.md", "scripts/a-tool"]))


class RatchetPathsTest(PlanCase):
    """The ratchets' path filters: each prints the paths that select its step."""

    def test_coupling(self):
        paths = ["web/src/main/scala/A.scala", "web/src/main/java/B.java", "web/src/test/scala/C.scala",
                 "coupling.sbt", "project/Coupling.scala", "test/resources/coupling-layers.tsv",
                 "scripts/ci/coupling_ratchet.py", "docs/a.md"]
        self.assertEqual(paths[:2] + paths[3:7], self.plan("--coupling-plan", paths))

    def test_quality(self):
        paths = ["worker/src/main/scala/A.scala", "worker/src/main/java/B.java", "quality/baselines/measure-rules.tsv",
                 "project/Dependencies.scala", "test/resources/length-baseline.tsv", "vendor/ratchets/python/ratchets/naming.py",
                 "scripts/ratchets_lib/design_rules.py", "project/Coupling.scala", "test/resources/scala-mixed-baseline.tsv",
                 "docs/a.md"]
        self.assertEqual([paths[0]] + paths[2:9], self.plan("--quality-plan", paths))

    def test_js_quality(self):
        paths = ["web/src/main/assets/js/a.js", "infra/version-dashboard/src/a.ts", "scripts/js-quality-report",
                 "scripts/design-rules/design_check.py", "page-tests-playwright/tests/a.ts", "web/src/page/resources/a.js"]
        self.assertEqual(paths[:4], self.plan("--js-quality-plan", paths))

    def test_py_quality(self):
        paths = ["scripts/x.py", "scripts/x_test.py", "scripts/a-python-tool", "scripts/a-tool", "infra/bin/y.py",
                 "test/resources/py-quality-baseline.tsv", "test/resources/py-types-baseline.tsv", "pyrightconfig.json", "docs/z.py"]
        self.assertEqual(["scripts/x.py", "scripts/a-python-tool", "infra/bin/y.py",
                          "test/resources/py-quality-baseline.tsv", "test/resources/py-types-baseline.tsv", "pyrightconfig.json"],
                         self.plan("--py-quality-plan", paths))


class IdentityChangeTest(PlanCase):
    """`--identity-change`: `identity` when a path can move takes, nothing otherwise."""

    def test_take_paths(self):
        for path in ("identity/src/main/scala/A.scala", "common/src/main/resources/title-rules.tsv",
                     "common/src/main/scala/services/titles/TitleNormalizer.scala",
                     "test/resources/fixtures/identity-judgements.tsv",
                     "worker/src/main/scala/services/tmdb/A.scala"):
            self.assertEqual(["identity"], self.plan("--identity-change", ["docs/a.md", path]), path)

    def test_an_identity_spec_or_fixture_moves_no_take(self):
        self.assertEqual([], self.plan("--identity-change", ["identity/src/test/scala/ASpec.scala",
                                                             "test/resources/fixtures/corpus/a.tsv",
                                                             "common/src/main/scala/models/A.scala"]))


class UnitPlanTest(PlanCase):
    """`--unit-plan` and `--unit-universe`: the combined-tree verification's unit tests."""

    def test_a_module_whole(self):
        self.assertEqual(["web/Test/test"], self.plan("--unit-plan", ["web/src/main/scala/A.scala"]))
        self.assertEqual(["common/Test/test", "web/Test/test"],
                         self.plan("--unit-plan", ["web/src/test/scala/A.scala", "common/src/main/scala/B.scala"]))

    def test_outside_a_modules_sources_nothing(self):
        self.assertEqual([], self.plan("--unit-plan", ["web/README.md", "docs/a.md", "e2e/src/test/scala/A.scala"]))

    def test_the_workers_rest_row_read_from_the_build(self):
        self.assertEqual([WORKER_REST, "worker/testOnly scripts.RestShardSpec"],
                         self.plan("--unit-plan", ["worker/src/main/scala/A.scala"]))

    def test_an_identity_row_spec_changed_runs_by_name(self):
        self.assertEqual([WORKER_REST, "worker/testOnly scripts.RestShardSpec services.identity.ASpec tools.BSpec"],
                         self.plan("--unit-plan", ["worker/src/test/scala/services/identity/ASpec.scala",
                                                   "worker/src/test/scala/tools/BSpec.scala",
                                                   "worker/src/test/scala/scripts/RestShardSpec.scala"]))

    def test_the_universe(self):
        self.assertEqual(["base/Test/test", "http/Test/test", "common/Test/test", "identity/Test/test",
                          "testkit/Test/test", "scrapers/Test/test", "repochecks/Test/test", "web/Test/test",
                          "worker/testOnly * -services.identity.HeavyOneSpec -services.movies.HeavyRestSpec "
                          "-scripts.HeavyTwoSpec"],
                         self.plan("--unit-universe", []))

    def test_the_source_lints_not_already_run(self):
        self.assertEqual(["web/testOnly lint.WalkerSpec", "worker/testOnly tools.ScanSpec"],
                         self.plan("--source-lints", []))
        self.assertEqual(["worker/testOnly tools.ScanSpec"], self.plan("--source-lints", ["web/Test/test"]))
        self.assertEqual(["web/testOnly lint.WalkerSpec"], self.plan("--source-lints", [], None, "worker:tools.ScanSpec"))


class UnreadableBuildTest(PlanCase):
    """A build whose worker rows cannot be read: a command sbt refuses, never a guessed row."""
    EXTRA = {"build.sbt": "lazy val nothing = 1\n"}

    def test_fails_closed(self):
        self.assertEqual(["worker/build.sbt-WORKER_ROW-unreadable"],
                         self.plan("--unit-plan", ["worker/src/main/scala/A.scala"])[:1])
        self.assertEqual("worker/build.sbt-HeavyRows-unreadable", self.plan("--unit-universe", [])[-1])


class LintPlanTest(PlanCase):
    """`--lint-plan` and `--per-file-lints`: the registry's rows a change selects, `<module>:<spec>` a line."""

    def test_the_standing_lints_always(self):
        self.assertEqual(["web:lint.StandingSpec"], self.plan("--lint-plan", ["README"]))

    def test_a_pattern_row(self):
        self.assertEqual(["web:lint.StandingSpec", "web:lint.WorkflowSpec"],
                         self.plan("--lint-plan", [".github/workflows/a.yml"]))
        self.assertEqual(["web:lint.StandingSpec", "worker:lint.DockerSpec"], self.plan("--lint-plan", ["Dockerfile"]))

    def test_a_leading_star_slash_is_one_module(self):
        self.assertEqual(["web:lint.StandingSpec", "common:lint.MainSourcesSpec"],
                         self.plan("--lint-plan", ["web/src/main/scala/A.scala"]))
        self.assertEqual(["web:lint.StandingSpec"], self.plan("--lint-plan", ["a/b/src/main/scala/A.scala"]))

    def test_its_own_code_selects_it(self):
        self.assertEqual(["web:lint.StandingSpec", "scrapers:lint.CodeOnlySpec"],
                         self.plan("--lint-plan", ["scrapers/src/test/scala/A.scala"]))

    def test_a_dash_row_never(self):
        self.assertNotIn("worker:lint.ServerSpec", self.plan("--lint-plan", ["worker/src/test/scala/A.scala"]))

    def test_gitops_rows_only_with_the_manifests(self):
        self.assertNotIn("repochecks:deploy.GitopsSpec", self.plan("--lint-plan", ["infra/kubernetes/a.yaml"]))
        self.assertIn("repochecks:deploy.GitopsSpec",
                      self.plan("--lint-plan", ["infra/kubernetes/a.yaml"], {"PREPUSH_GITOPS": "1"}))

    def test_lintspecs_skipped_leaves_the_standing_rows(self):
        self.assertEqual(["web:lint.StandingSpec"],
                         self.plan("--lint-plan", [".github/workflows/a.yml"], {"PREPUSH_SKIP": "lintspecs"}))

    def test_per_file(self):
        self.assertEqual(["web:lint.PerFileSpec"], self.plan("--per-file-lints", ["docs/a.md"]))
        self.assertEqual([], self.plan("--per-file-lints", ["docs/a.md", "web/src/test/scala/A.scala"]))
        self.assertEqual([], self.plan("--per-file-lints", [".github/workflows/a.yml"]))


class ScriptTestPlanTest(PlanCase):
    """`--script-test-plan`: run-script-tests' own selection for the paths, a test a line (its first column)."""

    def test_the_runners_selection(self):
        self.assertEqual(["scripts/a-test.sh", "scripts/b-test.sh"],
                         self.plan("--script-test-plan", ["scripts/a.sh", "scripts/b.py"]))


class FailureSummaryTest(PlanCase):
    """`--failure-summary <log>`: every failing test with its message's first lines, then sbt's [error] lines."""

    def summary(self, text: str) -> List[str]:
        log = self.write("run.log", text)
        done = self.hook("--failure-summary", log)
        self.assertEqual(0, done.code, done.output)
        return lines(done.stdout)

    def test_failures_first_then_errors(self):
        text = "".join(f"[info] - passing {n}\n" for n in range(100)) + (
            "[info] - a case *** FAILED ***\n[info]   expected 1\n[info]   got 2\n[info]   at A.scala:3\n"
            "[info]   line four\n[info]   line five\n[info] - next\n[error] Failed tests:\n[error] \tASpec\n")
        self.assertEqual(["[info] - a case *** FAILED ***", "[info]   expected 1", "[info]   got 2",
                          "[info]   at A.scala:3", "[info]   line four", "[error] Failed tests:", "[error] \tASpec"],
                         self.summary(text))

    def test_no_failure_line_shows_the_logs_end(self):
        text = "".join(f"line {n}\n" for n in range(30)) + "population walk: hidden\n"
        self.assertEqual([f"line {n}" for n in range(10, 30)], self.summary(text))


class NotAPlanModeTest(PlanCase):
    """A plan mode prints only; outside the checkout's root it still answers for the hook's own tree."""

    def test_plan_from_a_subdirectory(self):
        done = self.run_tool("--plan", cwd=self.path("repo", "scripts"), stdin="ios/A.swift\n",
                             tool=self.path("repo", "scripts", "hooks", "pre-push"))
        self.assertEqual(["mobilequality", "ios"], lines(done.stdout))



class PlanFailsClosedTest(PlanCase):
    """A plan that cannot find its checkout exits nonzero SAYING WHY on stderr (agentctl reads the exit as "the hook's
    plan could not be read" and checks the change again) -- never silently."""

    def test_no_checkout_is_said(self):
        os.makedirs(self.path("elsewhere"))
        done = self.run_tool("--plan", cwd=self.path("elsewhere"), stdin="ios/A.swift\n",
                             env={"GIT_CEILING_DIRECTORIES": self.path()}, tool=self.path("repo", "scripts", "hooks", "pre-push"))
        self.assertEqual(1, done.code, done.output)
        self.assertIn("pre-push --plan: no checkout: git rev-parse --show-toplevel exited 128", done.stderr)


class UnreadTableTest(PlanCase):
    """A selection whose input table cannot be read is no selection: the plan exits nonzero (the run BLOCKS) rather than
    selecting no self-test for the paths a test reads."""

    def test_a_failing_reads_listing_fails_the_plan(self):
        done = self.hook("--plan", stdin="docs/read-by-a-test.md\n", env={"STUB_READS_EXIT": "3"})
        self.assertEqual(1, done.code, done.output)
        self.assertEqual("", done.stdout)
        self.assertIn("run-script-tests --reads exited 3", done.stderr)

    def test_a_checkout_with_no_runner_has_no_self_tests_to_select(self):
        os.remove(os.path.join(self.checkout, "scripts", "run-script-tests"))
        done = self.hook("--plan", stdin="docs/read-by-a-test.md\n")
        self.assertEqual(0, done.code, done.output)


class AgentctlReadsTest(PlanCase):
    """What agentctl reads off the hook's TEXT at main: each mode it may ask as `<mode>)` (~/bin
    lib/agentctl/queuerecheck.py hook_text_modes; stage 1's one `a|b|...)` arm hid every mode but the last, so its
    MINIMAL RECHECKS read "the hook has no plan saying what its checks read"), the dry runs, land/ ref support."""

    def test_every_mode_it_may_ask_is_an_arm_of_its_own(self):
        text = FILES.read_text(f"{self.checkout}/{HOOK}")
        for mode in ("--plan", "--compile-plan", "--coupling-plan", "--quality-plan", "--lint-plan",
                     "--script-test-plan", "--per-file-lints"):
            self.assertIn(f"{mode})", text, mode)
        for literal in ("--checks-only", "--verify-only", "refs/heads/land/"):
            self.assertIn(literal, text)
        for mode in ("--plan", "--per-file-lints", "--failure-summary"):  # and each arm answers
            self.assertEqual(0, self.hook(mode, *(["/dev/null"] if mode == "--failure-summary" else [])).code, mode)


class CheckoutRefusalTest(unittest.TestCase):
    def test_a_found_root_is_no_refusal(self) -> None:
        self.assertEqual("", pre_push.checkout_refusal("--plan", 0, "/repo", ""))

    def test_a_failed_git_or_an_empty_root_is_refused_saying_the_exit(self) -> None:
        self.assertIn("exited 128 (fatal: not a git repository)", pre_push.checkout_refusal("--plan", 128, "", "fatal: not a git repository\n"))
        self.assertIn("exited 0 (no answer)", pre_push.checkout_refusal("--plan", 0, "", ""))


if __name__ == "__main__":
    unittest.main()
