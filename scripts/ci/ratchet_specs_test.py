#!/usr/bin/env python3
"""ratchet_specs.py: the registry of the ratchets the diff shows -- each family's kinds are the kinds its engine `Spec` holds
(so a kind added to a ratchet shows in `scripts/ratchet-diff` without a second list), every baseline file is registered
once per kind, and the diff reads the registry: its table order, its `--<family>-rows` flags and its row printing."""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from typing import Dict, Set

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
sys.path.insert(1, os.path.join(ROOT, "scripts", "lib"))
import ratchet_diff  # noqa: E402
import ratchet_specs  # noqa: E402


class RegistryTest(unittest.TestCase):
    def test_a_family_with_a_spec_has_the_kinds_its_spec_holds(self) -> None:
        for family in ratchet_specs.FAMILIES:
            if family.spec is not None:
                held = set(family.spec.kinds) - {ratchet_specs.CLONE}
                # the no-synchronized baseline also holds its legacy `sleep-use` rows, which its spec no longer admits
                self.assertTrue(held <= set(family.kinds), (family.name, held - set(family.kinds)))
                self.assertEqual(family.baseline, family.spec.baseline)

    def test_a_kind_is_registered_once_per_family_and_every_baseline_exists(self) -> None:
        seen = [(f.name, kind) for f in ratchet_specs.FAMILIES for kind in f.kinds]
        self.assertEqual(len(seen), len(set(seen)))
        for family in ratchet_specs.FAMILIES:
            self.assertTrue(os.path.isfile(os.path.join(ROOT, family.baseline)), family.baseline)

    def test_every_kind_a_baseline_holds_is_registered(self) -> None:
        registered: Dict[str, Set[str]] = {}
        for family in ratchet_specs.FAMILIES:
            registered.setdefault(family.baseline, set()).update(family.kinds)
        for baseline, kinds in registered.items():
            with open(os.path.join(ROOT, baseline)) as f:
                held = {line.split("\t")[0] for line in f if line.strip() and not line.startswith("#")} - {"limit"}
            self.assertEqual(set(), held - kinds, f"{baseline} holds kinds the ratchet diff does not read")

    def test_a_kind_two_baselines_share_is_limited_by_its_own_baseline(self) -> None:
        design = ratchet_specs.family_named("design")
        for kind in ("fanout", "databag", "datafanout", "distance"):
            self.assertIn(kind, design.kinds)
            self.assertNotIn(kind, design.zero_limit)
            self.assertIn(kind, ratchet_specs.family_named("coupling").kinds)

    def test_the_diff_reads_the_registry(self) -> None:
        self.assertEqual(ratchet_specs.metrics(), ratchet_diff.METRICS)
        self.assertEqual(["quality", "coupling", "js", "kotlin", "swift", "nix", "terraform", "twirl", "sync"], ratchet_specs.measured_names())

    def test_every_measured_family_has_its_rows_flag(self) -> None:
        done = subprocess.run([sys.executable, os.path.join(HERE, "ratchet_diff.py"), "--help"], capture_output=True, text=True)
        for name in ratchet_specs.measured_names():
            self.assertIn(f"--{name}-rows", done.stdout)

    def test_the_cli_measures_exactly_the_registered_families(self) -> None:
        sys.path.insert(0, os.path.join(ROOT, "scripts"))
        import ratchet_diff_cli
        self.assertEqual(sorted(ratchet_specs.measured_names()), sorted(name for name, *_ in ratchet_diff_cli.MEASURES))


if __name__ == "__main__":
    unittest.main()
