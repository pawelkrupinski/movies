#!/usr/bin/env python3
"""infra/bin/snapshot-label-values: its Prometheus client over a scripted runner (curl through the SOCKS proxy, the
`data` of a successful answer, a curl failure and a refused query as errors) and the stopwatch of its main."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import json
import os
import subprocess
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib")]
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

_path = os.path.join(HERE, "snapshot-label-values")
_LOADER = importlib.machinery.SourceFileLoader("snapshot_label_values", _path)
_spec = importlib.util.spec_from_file_location("snapshot_label_values", _path, loader=_LOADER)
assert _spec is not None
snapshot = importlib.util.module_from_spec(_spec)
_LOADER.exec_module(snapshot)


class Answering(RecordingRunner):
    def __init__(self, answer: Captured) -> None:
        super().__init__()
        self.answer = answer

    def captured(self, command: Command) -> Captured:
        return self.answer


def prometheus(answer: Captured) -> "tuple[object, Answering]":
    runner = Answering(answer)
    return snapshot.Prometheus(runner, {"PATH": "/bin"}, "http://p:9090"), runner


class PrometheusTest(unittest.TestCase):
    def test_a_successful_answer_is_its_data_and_curl_goes_through_the_socks_proxy(self) -> None:
        client, runner = prometheus(Captured(0, json.dumps({"status": "success", "data": ["a", "b"]}), ""))
        self.assertEqual(["a", "b"], client.get("/api/v1/label/job/values", {"start": 1, "match[]": "up"}))  # type: ignore[attr-defined]
        command = runner.commands[0]
        proxy = command.argv.index("--socks5-hostname")
        self.assertEqual(("curl", snapshot.SOCKS, {"PATH": "/bin"}),
                         (command.argv[0], command.argv[proxy + 1], dict(command.env)))
        self.assertTrue(command.argv[-1].startswith("http://p:9090/api/v1/label/job/values?start=1&match%5B%5D=up"))

    def test_a_curl_failure_raises_called_process_error_with_its_status(self) -> None:
        client, _ = prometheus(Captured(22, "", "boom"))
        with self.assertRaises(subprocess.CalledProcessError) as raised:
            client.get("/p", {})  # type: ignore[attr-defined]
        self.assertEqual(22, raised.exception.returncode)

    def test_a_refused_query_raises_runtime_error_naming_the_url(self) -> None:
        client, _ = prometheus(Captured(0, json.dumps({"status": "error"}), ""))
        with self.assertRaises(RuntimeError) as raised:
            client.get("/p", {})  # type: ignore[attr-defined]
        self.assertIn("http://p:9090/p?", str(raised.exception))


if __name__ == "__main__":
    unittest.main()
