"""run_alert_backtest.py's cases, on an in-memory disk and scripted processes."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable, List, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_alert_backtest as rab  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"PATH": "/usr/bin", "RUNNER_TEMP": "/tmp/r", "GITHUB_STEP_SUMMARY": "/summary"}
LOG = ["backtesting 3 rules", "noise", "replay window 7d", "  - rule_a: fired", "ok"]


class BacktestTest(unittest.TestCase):
    def run_it(self, status: int = 0, venv: Tuple[int, str] = (0, "/venv/bin\n"),
               lines: Sequence[str] = LOG) -> Tuple[int, Files, List[str], List[Sequence[str]]]:
        files = Files.in_memory()
        said: List[str] = []
        streamed: List[Sequence[str]] = []
        files.write_text("/work/infra/test/alert-backtest.json", "{}")
        files.write_text("/work/infra/test/metric-names.json", "[]")

        def capture(argv: Sequence[str]) -> Tuple[int, str]:
            return venv if argv[0].endswith("python-venv") else (0, " infra/test/alert-backtest.json | 2 +-\n")

        def stream(argv: Sequence[str], on_line: Callable[[str], None]) -> int:
            streamed.append(argv)
            for line in lines:
                on_line(line)
            return status

        code = rab.backtest(ENV, files, capture, stream, said.append)
        return code, files, said, streamed

    def test_the_backtest_runs_with_the_yaml_venv_first_on_path(self) -> None:
        _, _, _, streamed = self.run_it()
        self.assertEqual([["env", "PATH=/venv/bin:/usr/bin", "infra/bin/backtest-alerts", "--source", "snapshot"]], streamed)

    def test_the_log_is_kept_shown_and_the_results_copied_for_the_artifact(self) -> None:
        _, files, said, _ = self.run_it()
        self.assertEqual("\n".join(LOG) + "\n", files.read_text("/tmp/r/backtest.log"))
        self.assertEqual(["\n".join(LOG)], said)
        self.assertEqual(("{}", "[]"), (files.read_text("/tmp/r/alert-backtest.json"), files.read_text("/tmp/r/metric-names.json")))

    def test_the_summary_carries_the_headlines_and_the_diff_against_the_baseline(self) -> None:
        _, files, _, _ = self.run_it()
        self.assertEqual("### Alert backtest\n```\nbacktesting 3 rules\nreplay window 7d\n  - rule_a: fired\nok\n```\n"
                         "### Against the checked-in baseline\n```\n infra/test/alert-backtest.json | 2 +-\n```\n",
                         files.read_text("/summary"))

    def test_the_backtests_failure_is_the_steps_after_the_summary_is_written(self) -> None:
        code, files, _, _ = self.run_it(status=1, lines=["FAILED rule_b"])
        self.assertEqual(1, code)
        self.assertIn("FAILED rule_b", files.read_text("/summary"))

    def test_a_venv_that_cannot_be_made_fails_the_step_before_any_backtest(self) -> None:
        with self.assertRaises(SystemExit):
            self.run_it(venv=(2, ""))

    def test_a_log_with_no_headline_still_gets_a_summary(self) -> None:
        self.assertIn("```\n```\n### Against", rab.summary("nothing\n", ""))


if __name__ == "__main__":
    unittest.main()
