#!/usr/bin/env python3
"""stage-nixos-closures.host_choice: the hosts a run stages from the flake's declared ones, or why it stages none."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
_loader = importlib.machinery.SourceFileLoader("stage_nixos_closures", os.path.join(HERE, "stage-nixos-closures"))
_spec = importlib.util.spec_from_loader(_loader.name, _loader)
assert _spec is not None
stage = importlib.util.module_from_spec(_spec)
_loader.exec_module(stage)


class HostChoiceTest(unittest.TestCase):
    def test_no_names_asked_stages_every_declared_host_and_names_asked_only_those(self) -> None:
        self.assertEqual((["a", "b"], None), stage.host_choice([], ["a", "b"], None))
        self.assertEqual((["b"], None), stage.host_choice(["b"], ["a", "b"], None))

    def test_an_unreadable_flake_stages_nothing_and_says_why(self) -> None:
        chosen, why = stage.host_choice([], None, "boom")
        self.assertEqual((None, True), (chosen, "NOTHING was staged: boom" in why))

    def test_an_unknown_name_or_an_empty_flake_is_refused(self) -> None:
        self.assertEqual((None, "no such configuration: x, y"), stage.host_choice(["a", "x", "y"], ["a"], None))
        self.assertEqual((None, "this flake declares no host configurations, so nothing was staged"),
                         stage.host_choice([], [], None))


if __name__ == "__main__":
    unittest.main()
