#!/usr/bin/env python3
# Purpose: Hold android/settings.gradle.kts to reading Maven Central through Google's mirror first
"""Gradle reads Maven Central's artifacts from Google's mirror of it, before Maven Central itself.

Maven Central answers the shared GitHub runner addresses 429 ("Too Many Requests"): Order
independence #142's android-instrumented leg failed all three fetch-retry tries on
error_prone_annotations-2.30.0.jar after a Renovate bump left it out of the restored cache, as
#51 / #52 had on Robolectric's android-all. Gradle moves on to the next repository only on a
404, never on a 429, so the mirror must come FIRST; Maven Central stays after it for an
artifact the mirror has not copied yet (a 404 there). sbt reads the same mirror
(scripts/ci/coursier-mirror-as-central.sh).
"""
import re
import unittest
from pathlib import Path

SETTINGS = Path(__file__).resolve().parent.parent / "settings.gradle.kts"
MIRROR = "https://maven-central.storage-download.googleapis.com/maven2/"


def repositories_block(text: str, section: str) -> str:
    """The body of `<section> { repositories { ... } }`, braces balanced."""
    start = text.index(section)
    opening = text.index("repositories {", start) + len("repositories {")
    depth = 1
    for index in range(opening, len(text)):
        depth += {"{": 1, "}": -1}.get(text[index], 0)
        if depth == 0:
            return text[opening:index]
    raise ValueError(f"unbalanced repositories block in {section}")


def repository_order(block: str) -> list[str]:
    """The repositories a block declares, in order: `google`, `mirror`, `mavenCentral`, `gradlePluginPortal`."""
    found = [(match.start(), name) for name, pattern in (
        ("google", r"\bgoogle\s*[({]"),
        ("mirror", re.escape(f'maven("{MIRROR}")')),
        ("mavenCentral", r"\bmavenCentral\(\)"),
        ("gradlePluginPortal", r"\bgradlePluginPortal\(\)"),
    ) for match in re.finditer(pattern, block)]
    return [name for _, name in sorted(found)]


class GradleRepositoriesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.text = SETTINGS.read_text()

    def test_dependencies_come_from_the_mirror_before_maven_central(self) -> None:
        order = repository_order(repositories_block(self.text, "dependencyResolutionManagement"))
        self.assertEqual(["google", "mirror", "mavenCentral"], order)

    def test_plugins_come_from_the_mirror_before_maven_central(self) -> None:
        order = repository_order(repositories_block(self.text, "pluginManagement"))
        self.assertEqual(["google", "mirror", "mavenCentral", "gradlePluginPortal"], order)

    def test_no_module_is_held_to_one_repository(self) -> None:
        # An exclusiveContent rule would keep a module from Maven Central's fallback.
        self.assertNotIn("exclusiveContent", self.text)


if __name__ == "__main__":
    unittest.main()
