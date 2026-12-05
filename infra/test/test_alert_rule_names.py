#!/usr/bin/env python3
"""Every alert name is defined once across the rule files.

A name defined in two files (IdentityAgreementBackfillStalled, 2026-12-05: identity-agreement.rules held a six-hour hold,
identity-matching.rules a three-hour stall check) fires twice with two meanings under one name, and the promtool suite
of one file never sees the other's. Each alert lives in the file that owns its concept. A severity ladder (ProbeFailing: warning at 10 minutes, critical at
20) is one name at two severities by design, so the key is the name and its severity.

Run: python3 infra/test/test_alert_rule_names.py   (also run by test_alert_rules.sh)
"""

import glob
import os
import unittest
from typing import Dict, List

import yaml

HERE = os.path.dirname(os.path.abspath(__file__))
RULES = os.path.join(os.path.dirname(HERE), "nix", "files", "monitoring", "rules")
# One alert, one rule a family by design: app_metrics_absent.py writes AppMetricAbsent once for each guarded metric family.
GENERATED = ("app-metrics-absent.rules",)


def alert_names(text: str) -> List[str]:
    """The alerts of one rule file's groups, each as `Name` or, with a severity label, `Name (severity)`."""
    groups = (yaml.safe_load(text) or {}).get("groups", [])
    return [f'{rule["alert"]} ({rule["labels"]["severity"]})' if "severity" in rule.get("labels", {}) else rule["alert"]
            for group in groups for rule in group.get("rules", []) if "alert" in rule]


def duplicates(files: Dict[str, str]) -> Dict[str, List[str]]:
    """Each alert (name and severity) defined more than once (in one file or across files) -> the files defining it, once per definition."""
    owners: Dict[str, List[str]] = {}
    for path, text in sorted(files.items()):
        for name in alert_names(text):
            owners.setdefault(name, []).append(path)
    return {name: paths for name, paths in owners.items() if len(paths) > 1}


def read_all(paths: List[str]) -> Dict[str, str]:
    out: Dict[str, str] = {}
    for path in paths:
        with open(path, encoding="utf-8") as f:
            out[os.path.basename(path)] = f.read()
    return out


class AlertNamesAreUnique(unittest.TestCase):
    def test_no_alert_is_defined_twice_in_the_rule_files(self) -> None:
        files = read_all([p for p in sorted(glob.glob(os.path.join(RULES, "*.rules"))) if os.path.basename(p) not in GENERATED])
        self.assertTrue(files, "no rule files found")
        self.assertEqual({}, duplicates(files))

    def test_a_name_defined_in_two_files_is_found_with_both(self) -> None:
        one = "groups:\n  - name: a\n    rules:\n      - alert: Same\n        expr: up\n        labels: {severity: warning}\n      - alert: Only\n        expr: up\n"
        two = "groups:\n  - name: b\n    rules:\n      - record: r\n        expr: up\n      - alert: Same\n        expr: up\n        labels: {severity: warning}\n"
        self.assertEqual({"Same (warning)": ["one.rules", "two.rules"]}, duplicates({"one.rules": one, "two.rules": two}))

    def test_a_name_defined_twice_in_one_file_is_found(self) -> None:
        text = "groups:\n  - name: a\n    rules:\n      - alert: Same\n        expr: up\n        labels: {severity: warning}\n  - name: b\n    rules:\n      - alert: Same\n        expr: up\n        labels: {severity: warning}\n"
        self.assertEqual({"Same (warning)": ["one.rules", "one.rules"]}, duplicates({"one.rules": text}))

    def test_one_name_at_two_severities_is_a_ladder_not_a_duplicate(self) -> None:
        rule = "      - alert: Ladder\n        expr: up\n        labels: {severity: %s}\n"
        text = "groups:\n  - name: a\n    rules:\n" + rule % "warning" + rule % "critical"
        self.assertEqual({}, duplicates({"one.rules": text}))


if __name__ == "__main__":
    unittest.main(verbosity=2)
