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
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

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


class ScriptedCommands:
    """Commands answering from a table by their first words, recording every call."""

    def __init__(self, answers: Dict[str, Any]) -> None:
        self.answers, self.calls = answers, []

    def captured(self, argv: List[str], stdin: Any) -> Any:
        self.calls.append((argv[:3], stdin))
        return self.answers.get(" ".join(argv[:2]), (0, ""))

    def passed_through(self, argv: List[str], stdin: Any) -> int:
        self.calls.append((argv[:3], stdin))
        return self.answers.get(" ".join(argv[:2]), (0, ""))[0]

    def run_with(self, argv: List[str], env: Dict[str, str]) -> int:
        self.calls.append((argv[:3], env.get("DRY_RUN")))
        return 0


class CommandsTest(unittest.TestCase):
    def test_each_command_runs_through_the_runner_with_its_stdin_and_environment(self) -> None:
        runner = RecordingRunner()
        commands = edge.Commands(runner, {"A": "1"})
        commands.captured(["openssl", "rand"], None)
        commands.passed_through(["secrets", "set"], "value\n")
        commands.run_with(["secrets", "run"], {"B": "2"})
        self.assertEqual([(["openssl", "rand"], {"A": "1"}, None, True), (["secrets", "set"], {"A": "1"}, "value\n", False),
                          (["secrets", "run"], {"B": "2"}, None, False)],
                         [(list(c.argv), dict(c.env), c.input, c.stderr_through) for c in runner.commands])

    def test_a_captured_command_answers_its_status_and_stdout(self) -> None:
        class Answering(RecordingRunner):
            def captured(self, command: Command) -> Captured:
                return Captured(3, "out\n", "")
        self.assertEqual((3, "out\n"), edge.Commands(Answering(), {}).captured(["x"], None))


class ApplyTest(unittest.TestCase):
    def apply(self, answers: Dict[str, Any], dry: bool) -> ScriptedCommands:
        commands = ScriptedCommands(answers)
        edge.Apply(commands, {}, "/x/tool.py", "python3").apply(dry)
        return commands

    def test_a_key_already_in_the_vault_is_not_minted_again(self) -> None:
        commands = self.apply({"secrets list": (0, "OTHER  d\nEDGE_CHECK_KEY  d\n")}, dry=False)
        self.assertFalse([c for c, _ in commands.calls if c[:2] == ["secrets", "set"]])
        self.assertIn((["secrets", "run", "movies"], "0"), commands.calls)

    def test_a_dry_run_mints_nothing_and_runs_the_zones_step_dry(self) -> None:
        commands = self.apply({"secrets list": (0, "")}, dry=True)
        self.assertFalse([c for c, _ in commands.calls if c[:2] == ["secrets", "set"]])
        self.assertIn((["secrets", "run", "movies"], "1"), commands.calls)

    def test_a_failed_command_stops_the_run_with_its_status(self) -> None:
        with self.assertRaises(edge.Failed) as raised:
            self.apply({"secrets unlock": (7, "")}, dry=False)
        self.assertEqual(7, raised.exception.code)


if __name__ == "__main__":
    unittest.main()
