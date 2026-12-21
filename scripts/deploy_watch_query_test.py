#!/usr/bin/env python3
"""scripts/deploy_watch.py's Prometheus query: the command it runs and how an answer is read."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import deploy_watch  # noqa: E402
from tool_process import Captured  # noqa: E402


class QueryCommandTest(unittest.TestCase):
    def test_the_override_command_gets_the_query_as_its_last_argument(self) -> None:
        self.assertEqual(["my", "tool", "up"], deploy_watch.query_command({"DEPLOY_WATCH_QUERY": "my tool"}, "up"))

    def test_by_default_it_is_ssh_monitoring_1_curl_of_the_given_prometheus(self) -> None:
        command = deploy_watch.query_command({"DEPLOY_WATCH_PROMETHEUS": "http://p:9"}, "up{a='b'}")
        self.assertEqual(["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=15", "monitoring-1"], command[:6])
        self.assertIn("http://p:9/api/v1/query", command[6])
        self.assertIn("'up{a='\"'\"'b'\"'\"'}'", command[6])


class QueryResultTest(unittest.TestCase):
    def test_a_success_answer_gives_its_result_vector(self) -> None:
        done = Captured(0, '{"status":"success","data":{"result":[{"v":1}]}}', "")
        self.assertEqual([{"v": 1}], deploy_watch.query_result(done))

    def test_an_unreadable_answer_names_the_exit_and_the_stderr(self) -> None:
        with self.assertRaisesRegex(RuntimeError, r"unreadable answer \(exit 7\): boom"):
            deploy_watch.query_result(Captured(7, "", "boom"))

    def test_a_failed_query_names_the_error(self) -> None:
        with self.assertRaisesRegex(RuntimeError, "query failed: bad"):
            deploy_watch.query_result(Captured(0, '{"status":"error","error":"bad"}', ""))


if __name__ == "__main__":
    unittest.main()
