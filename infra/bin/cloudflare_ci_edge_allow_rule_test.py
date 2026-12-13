#!/usr/bin/env python3
"""cloudflare_ci_edge_allow.custom_rule_change: the one change a zone's custom-rules entrypoint needs, or none."""
import json
import os
import sys
import unittest
from typing import Any, Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import cloudflare_ci_edge_allow as edge  # noqa: E402
from seams.tool_http import Http, Request, Response  # noqa: E402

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


class ZonesApiTest(unittest.TestCase):
    """Zones.api over Http.in_memory: the request it sends and what it makes of each answer."""

    def zones(self, status: int, payload: Any) -> "tuple[edge.Zones, List[Request]]":
        sent: List[Request] = []

        def answer(request: Request) -> Response:
            sent.append(request)
            return Response(status, json.dumps(payload).encode())

        env = {"CLOUDFLARE_API_TOKEN": "tok", "EDGE_CHECK_KEY": "k", "CLOUDFLARE_API_URL": "http://cf"}
        return edge.Zones(env, Http.in_memory(answer)), sent

    def test_a_request_carries_the_bearer_token_the_json_body_and_a_30_second_timeout(self) -> None:
        zones, sent = self.zones(200, {"result": []})
        self.assertEqual({"result": []}, zones.api("POST", "/p", {"a": 1}))
        request = sent[0]
        self.assertEqual(("POST", "http://cf/p", b'{"a": 1}', 30), (request.method, request.url, request.body, request.timeout))
        self.assertEqual({"authorization": "Bearer tok", "content-type": "application/json"}, dict(request.headers))

    def test_a_404_on_a_get_is_its_payload_and_any_other_failure_ends_the_run_with_the_errors(self) -> None:
        zones, _ = self.zones(404, {"result": None})
        self.assertEqual({"result": None}, zones.api("GET", "/p"))
        zones, _ = self.zones(403, {"errors": ["denied"]})
        with self.assertRaises(SystemExit) as stopped:
            zones.api("GET", "/p")
        self.assertEqual("Cloudflare GET /p: HTTP 403 ['denied']", stopped.exception.code)


if __name__ == "__main__":
    unittest.main()
