#!/usr/bin/env python3
"""nix_stage_steps.host_names: the names `nix eval --json .#nixosConfigurations --apply builtins.attrNames` listed, and
none when nix failed or said anything but a JSON array (the black-box cases of nix_stage_steps_test.py run the steps
around it)."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(1, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import nix_stage_steps  # noqa: E402


class HostNamesTest(unittest.TestCase):
    def test_a_json_array_is_its_names(self) -> None:
        self.assertEqual(nix_stage_steps.host_names(0, '["mongo-1", "monitoring-1"]'), ["mongo-1", "monitoring-1"])

    def test_a_failed_eval_lists_none_whatever_it_printed(self) -> None:
        self.assertEqual(nix_stage_steps.host_names(1, '["mongo-1"]'), [])

    def test_output_that_is_no_json_or_no_array_lists_none(self) -> None:
        self.assertEqual(nix_stage_steps.host_names(0, "error: boom"), [])
        self.assertEqual(nix_stage_steps.host_names(0, '{"a": 1}'), [])


if __name__ == "__main__":
    unittest.main()
