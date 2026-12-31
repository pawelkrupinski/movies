#!/usr/bin/env python3
"""No rule takes a quantile over a day or more of a RECORDING's raw samples: it reads it through a subquery resolution.

A recording is written at every evaluation, 15 s (files/monitoring/prometheus.yaml's evaluation_interval), so
`quantile_over_time(0.5, kinowo:x:p50_1h[7d])` hands the quantile 40320 samples per series, which it copies and sorts at
every evaluation of the rule. Over the alert backtest's day windows at a 60 s step, the three alerts written that way
(IdentityAgreementCostRegression, IdentityAgreementAllocationRegression, WorkerAllocationRateRegression) took 520-1300 s
a window and three quarters of the run's query time (Alert backtest run 52754472602, 2026-12-30: 2801 s of a 60-minute
job), and monitoring-1 paid the same sort every 15 s. `[7d:5m]` reads 2016 points, and a recording smoothed over an hour
or more moves too slowly for that sampling to change the median. A raw series' density is its scrape's, unknown here,
so only recordings (a name with a colon) are held.

Run: python3 infra/test/test_alert_rule_costs.py   (also run by test_alert_rules.sh)
"""

import glob
import os
import re
import unittest
from typing import Dict, List

import yaml

HERE = os.path.dirname(os.path.abspath(__file__))
RULES = os.path.join(os.path.dirname(HERE), "nix", "files", "monitoring", "rules")
LIMIT_SECONDS = 86400
UNIT_SECONDS = {"s": 1, "m": 60, "h": 3600, "d": 86400, "w": 604800, "y": 31536000}
# quantile_over_time(<q>, <recording>{...}[<range>]) -- a bare range: a subquery's `[<range>:<step>]` does not match.
BARE_QUANTILE_OF_RECORDING = re.compile(
    r"quantile_over_time\(\s*[0-9.]+\s*,\s*([a-zA-Z_][\w]*:[\w:]*)\s*(?:\{[^}]*\})?\s*\[((?:\d+[smhdwy])+)\]")


def range_seconds(text: str) -> int:
    return sum(int(n) * UNIT_SECONDS[unit] for n, unit in re.findall(r"(\d+)([smhdwy])", text))


def costly_quantiles(text: str) -> List[str]:
    """Each rule of one rule file taking a quantile over a day or more of a recording's raw samples: `rule: recording[range]`."""
    groups = (yaml.safe_load(text) or {}).get("groups", [])
    return [f'{rule.get("alert") or rule.get("record")}: {match.group(1)}[{match.group(2)}]'
            for group in groups for rule in group.get("rules", [])
            for match in BARE_QUANTILE_OF_RECORDING.finditer(str(rule.get("expr", "")))
            if range_seconds(match.group(2)) >= LIMIT_SECONDS]


def read_all(paths: List[str]) -> Dict[str, str]:
    out: Dict[str, str] = {}
    for path in paths:
        with open(path, encoding="utf-8") as f:
            out[os.path.basename(path)] = f.read()
    return out


def rules_file(expr: str) -> str:
    return "groups:\n  - name: g\n    rules:\n      - alert: A\n        expr: |\n          " + expr + "\n"


class QuantilesOfRecordingsAreSubqueried(unittest.TestCase):
    def test_no_rule_sorts_a_day_of_a_recordings_samples(self) -> None:
        files = read_all(sorted(glob.glob(os.path.join(RULES, "*.rules"))))
        self.assertTrue(files, "no rule files found")
        found = {name: costly for name, text in files.items() if (costly := costly_quantiles(text))}
        self.assertEqual({}, found)

    def test_a_week_of_a_recording_is_found(self) -> None:
        self.assertEqual(["A: kinowo:x:p50_1h[7d]"],
                         costly_quantiles(rules_file("x > 2 * quantile_over_time(0.5, kinowo:x:p50_1h[7d])")))

    def test_a_selector_and_a_compound_range_are_read(self) -> None:
        self.assertEqual(['A: kinowo:x:6h[1d12h]'],
                         costly_quantiles(rules_file('quantile_over_time(0.9, kinowo:x:6h{country="pl"}[1d12h])')))

    def test_a_subquery_resolution_passes(self) -> None:
        self.assertEqual([], costly_quantiles(rules_file("quantile_over_time(0.5, kinowo:x:p50_1h[7d:5m])")))

    def test_under_a_day_passes(self) -> None:
        self.assertEqual([], costly_quantiles(rules_file("quantile_over_time(0.5, kinowo:x:p50_1h[23h])")))

    def test_a_raw_series_is_not_held(self) -> None:
        self.assertEqual([], costly_quantiles(rules_file("quantile_over_time(0.5, kinowo_ci_job_seconds[42d])")))


if __name__ == "__main__":
    unittest.main()
