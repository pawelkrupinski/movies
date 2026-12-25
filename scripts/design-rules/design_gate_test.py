#!/usr/bin/env python3
# script-test-reads: scripts/ci/* scripts/design-rules/* scripts/lib/* scripts/ratchets_lib/* vendor/ratchets/python/* ratchets.tsv test/resources/design-rules.tsv vendor/ratchets/jvm/src/main/scala/ratchets/* scripts/py-quality/* scripts/js-quality/*
"""WHAT THE SHARED LIBRARY'S DESIGN GATE CANNOT KNOW ABOUT MOVIES (design_check.py is the library's, vendor/ratchets; the rules, the
extractors and the engine have their tests there): that the registry's rows (ratchets.tsv) name the same production Swift and Kotlin
as the mobile quality ratchet (which holds the mobile tests too), and that every language's constants agree with the one rules table (test/resources/design-rules.tsv)."""
from __future__ import annotations

import os
import re
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path[:0] = [os.path.join(ROOT, "scripts", name) for name in ("ratchets_lib", "lib", "ci")]
import ratchets_path  # noqa: E402
ratchets_path.enable()
import design_rules  # noqa: E402
from ratchets import config  # noqa: E402
from ratchets import design_languages  # noqa: E402
from ratchets import quality_languages  # noqa: E402
from ratchets import tool_process  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402

FILES = Files.here()
REGISTRY = config.load(FILES, ROOT, tool_process.environment())
RULES = design_rules.load(ROOT)


class RegistryTest(unittest.TestCase):
    def test_the_registry_names_the_mobile_quality_ratchets_production_code(self) -> None:
        for language, path in (("swift", "ios/Kinowo/A.swift"), ("kotlin", "android/app/src/main/j/A.kt"),
                               ("kotlin", "android/app/src/tuning/j/A.kt"), ("kotlin", "android/app/src/noTuning/j/A.kt")):
            self.assertTrue(quality_languages.enabled(REGISTRY)[language].holds(path), (language, path))
            self.assertTrue(design_languages.source_held(REGISTRY, language, path), (language, path))

    def test_the_mobile_test_trees_are_held_by_the_quality_ratchet_alone(self) -> None:
        # The owner's 4a (2026-12-25): the mobile tests are held to the quality limits, as the Scala tests are;
        # the design rules (effects, state, mixed) read production code only.
        for language, path in (("swift", "ios/Tests/A.swift"), ("swift", "ios/KinowoUITests/A.swift"),
                               ("kotlin", "android/app/src/test/j/A.kt"), ("kotlin", "android/app/src/androidTest/j/A.kt")):
            self.assertTrue(quality_languages.enabled(REGISTRY)[language].holds(path), (language, path))
            self.assertFalse(design_languages.source_held(REGISTRY, language, path), (language, path))

    def test_the_design_gate_holds_every_language_movies_measures(self) -> None:
        self.assertEqual(("scala", "py", "js", "swift", "kotlin"), design_languages.enabled(REGISTRY))
        self.assertTrue(FILES.is_file(os.path.join(ROOT, REGISTRY.setting("design-baseline"))))
        self.assertEqual("js", design_languages.language_of(REGISTRY, "web/src/main/twirl/x.scala.html.script0.js"))


# a Scala constant's `= value`, past the type the library states on every public val since v0.37.0 (`val X: Int = 9`)
ASSIGNED = r"(?::\s*\w+)?\s*=\s*"


class TableTest(unittest.TestCase):
    def scala_constant(self, path: str, pattern: str) -> str:
        with open(os.path.join(ROOT, path), encoding="utf-8") as f:
            found = re.search(pattern, f.read())
        self.assertIsNotNone(found, f"{pattern} in {path}")
        return found.group(1) if found else ""

    def test_every_languages_constants_agree_with_the_one_table(self) -> None:
        report = "vendor/ratchets/jvm/src/main/scala/ratchets/quality/QualityReport.scala"
        for kind in ("cognitive", "cyclomatic", "inner-defs", "method-lines"):
            self.assertEqual(RULES.limit(kind), float(self.scala_constant(report, rf'"{kind}" -> (\d+)')), kind)
        self.assertEqual(RULES.limit("file-lines"), float(self.scala_constant(report, r'"file-lines" -> (\d+)')))
        self.assertEqual(RULES.limit("clone-tokens"), float(self.scala_constant("vendor/ratchets/jvm/src/main/scala/ratchets/quality/Clones.scala", rf"MinimumTokens{ASSIGNED}(\d+)")))
        self.assertEqual(RULES.limit("fanout"), float(self.scala_constant("vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/Coupling.scala", rf"DefaultFanOutLimit{ASSIGNED}(\d+)")))
        self.assertEqual(RULES.limit("distance") * 100, float(self.scala_constant("vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/Coupling.scala", rf"DefaultDistanceLimit{ASSIGNED}(\d+)")))
        # the data guard: the Scala one (the library's bytecode/DataCoupling.scala, landed 2026-11-26) and the design gate share its thresholds
        for kind, constant in (("data-methods", "MethodCut"), ("data-decisions", "DecisionCut"),
                               ("datafanout", "DataFanOutLimit"), ("databag", "DataBagLimit")):
            self.assertEqual(RULES.limit(kind), float(self.scala_constant("vendor/ratchets/jvm/src/main/scala/ratchets/bytecode/DataCoupling.scala", rf"val {constant}{ASSIGNED}(\d+)")), kind)
        from ratchets import clone_groups  # the library's Python clone groups
        self.assertEqual(RULES.limit("clone-tokens"), clone_groups.MIN_TOKENS)
        self.assertEqual(RULES.limit("clone-tokens"), float(self.scala_constant("vendor/ratchets/node/js-quality/clones.js", r"MinTokens = (\d+)")))


if __name__ == "__main__":
    unittest.main()
