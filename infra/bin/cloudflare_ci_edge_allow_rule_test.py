#!/usr/bin/env python3
"""cloudflare_ci_edge_allow.custom_rule_change: the one change a zone's custom-rules entrypoint needs, or none."""
import os
import sys
import unittest
from typing import Any, Dict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cloudflare_ci_edge_allow as edge  # noqa: E402

RULE: Dict[str, Any] = {"ref": edge.REF, "action": "block", "enabled": True, "expression": "e1"}


def entry(**changes: Any) -> Dict[str, Any]:
    return {"id": "rs", "rules": [dict(RULE, id="r1", **changes)]}


class CustomRuleChangeTest(unittest.TestCase):
    def change(self, found: Any) -> Any:
        return edge.custom_rule_change("kinowo.net", "z1", found, RULE)

    def test_no_entrypoint_is_created_with_the_rule(self) -> None:
        what, method, path, body = self.change(None)
        self.assertEqual(("PUT", {"rules": [RULE]}), (method, body))
        self.assertTrue(path.endswith("entrypoint") and what.startswith("kinowo.net: create"))

    def test_an_entrypoint_without_our_rule_gets_it_first(self) -> None:
        _, method, path, body = self.change({"id": "rs", "rules": [{"ref": "other"}]})
        self.assertEqual(("POST", "/zones/z1/rulesets/rs/rules", {"index": 1}), (method, path, body["position"]))

    def test_a_drifted_or_disabled_rule_is_patched_and_a_current_one_left_alone(self) -> None:
        for drift in ({"expression": "old"}, {"action": "log"}, {"enabled": False}):
            _, method, path, body = self.change(entry(**drift))
            self.assertEqual(("PATCH", "/zones/z1/rulesets/rs/rules/r1", RULE), (method, path, body))
        self.assertIsNone(self.change(entry()))


if __name__ == "__main__":
    unittest.main()
