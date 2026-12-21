#!/usr/bin/env python3
"""scripts/rule_firing_prod.py's ssh query: the command and how its answer is read."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import rule_firing_prod  # noqa: E402
from tool_process import TIMED_OUT, Captured  # noqa: E402


class AskTest(unittest.TestCase):
    def test_the_command_is_a_batch_mode_ssh_curl_with_the_query_quoted(self) -> None:
        command = rule_firing_prod.ask_command("host-1", "a b")
        self.assertEqual(["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10", "host-1"], command[:6])
        self.assertIn("--data-urlencode 'query=a b'", command[6])

    def test_a_zero_exit_answers_its_stdout(self) -> None:
        self.assertEqual("{}", rule_firing_prod.answer_of("h", Captured(0, "{}", "")))

    def test_a_timeout_and_a_failure_raise_each_their_own_message(self) -> None:
        with self.assertRaisesRegex(RuntimeError, "ssh h timed out after 120 s"):
            rule_firing_prod.answer_of("h", Captured(TIMED_OUT, "", ""))
        with self.assertRaisesRegex(RuntimeError, "ssh h failed: denied"):
            rule_firing_prod.answer_of("h", Captured(255, "", " denied\n"))


if __name__ == "__main__":
    unittest.main()
