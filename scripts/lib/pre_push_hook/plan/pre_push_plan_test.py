#!/usr/bin/env python3
"""THE HEAVY ROWS' paths (pre_push_plan.heavy_rows): `itrest` for the test/resources files an integration spec reads, never the rest."""
from __future__ import annotations

import os
import re
import sys
from pathlib import Path
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from pre_push_hook.plan.pre_push_plan import heavy_rows  # noqa: E402

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), *[os.pardir] * 4))
IT_SOURCES = ("worker/src/it", "web/src/it", "itkit/src", "testkit/src/main")


def it_source_text() -> str:
    parts: list[str] = []
    for tree in IT_SOURCES:
        for directory, _, names in os.walk(os.path.join(ROOT, tree)):
            parts += [Path(directory, n).read_text(encoding="utf-8") for n in names if n.endswith((".scala", ".java"))]
    return "\n".join(parts)


class ItRestTest(unittest.TestCase):
    def test_a_baseline_or_rule_table_no_integration_spec_reads_selects_no_row(self) -> None:
        self.assertEqual([], heavy_rows(["test/resources/design-baseline.tsv", "test/resources/py-quality-baseline.tsv"], True))

    def test_the_recorded_fixtures_and_the_retry_table_select_the_rest_row(self) -> None:
        for path in ("test/resources/fixtures/identity-judgements.tsv", "test/resources/retry-classification.json"):
            self.assertIn("itrest", heavy_rows([path], True), path)

    def test_every_top_level_test_resource_an_integration_source_names_selects_the_rest_row(self) -> None:
        text = it_source_text()
        named = [name for name in sorted(os.listdir(os.path.join(ROOT, "test/resources")))
                 if re.search(r"(?<![A-Za-z0-9_.-])" + re.escape(name) + r"(?![A-Za-z0-9_-])", text)]
        self.assertTrue(named, "the scan found no named resource: the integration sources moved")
        for name in named:
            probe = f"test/resources/{name}/x" if os.path.isdir(os.path.join(ROOT, "test/resources", name)) else f"test/resources/{name}"
            self.assertIn("itrest", heavy_rows([probe], True), f"an integration source names test/resources/{name}: add it to IT_RESOURCES")


if __name__ == "__main__":
    unittest.main()
