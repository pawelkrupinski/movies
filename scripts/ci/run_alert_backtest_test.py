"""run_alert_backtest.py's cases, on an in-memory disk and scripted processes."""
from __future__ import annotations

import contextlib
import io
import os
import subprocess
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
        self.assertEqual([["env", "PYTHONUNBUFFERED=1", "PATH=/venv/bin:/usr/bin", "infra/bin/backtest-alerts", "--source", "snapshot"]], streamed)

    def test_the_log_is_kept_shown_and_the_results_copied_for_the_artifact(self) -> None:
        _, files, said, _ = self.run_it()
        self.assertEqual("\n".join(LOG) + "\n", files.read_text("/tmp/r/backtest.log"))
        self.assertEqual(list(LOG), said)
        self.assertEqual(("{}", "[]"), (files.read_text("/tmp/r/alert-backtest.json"), files.read_text("/tmp/r/metric-names.json")))

    def test_each_line_is_shown_as_it_comes_so_a_run_the_timeout_cancels_leaves_its_progress(self) -> None:
        said: List[str] = []

        def cancelled(argv: Sequence[str], on_line: Callable[[str], None]) -> int:
            on_line("  slow: HostDown took 70 s")
            raise KeyboardInterrupt

        with self.assertRaises(KeyboardInterrupt):
            rab.backtest(ENV, Files.in_memory(), lambda argv: (0, "/venv/bin\n"), cancelled, said.append)
        self.assertEqual(["  slow: HostDown took 70 s"], said)

    def test_the_summary_carries_the_headlines_and_the_diff_against_the_baseline(self) -> None:
        _, files, _, _ = self.run_it()
        self.assertEqual("### Alert backtest: ok\n```\nbacktesting 3 rules\nreplay window 7d\n  - rule_a: fired\nok\n```\n"
                         "### Against the checked-in baseline\n```\n infra/test/alert-backtest.json | 2 +-\n```\n",
                         files.read_text("/summary"))

    def test_the_backtests_failure_is_the_steps_after_the_summary_is_written(self) -> None:
        code, files, _, _ = self.run_it(status=1, lines=["FAILED rule_b"])
        self.assertEqual(1, code)
        self.assertIn("FAILED rule_b", files.read_text("/summary"))

    def test_a_venv_that_cannot_be_made_fails_the_step_before_any_backtest(self) -> None:
        code, files, said, streamed = self.run_it(venv=(1, ""))
        self.assertEqual((2, []), (code, streamed))
        self.assertEqual(["TOOL ERROR -- no python with PyYAML: scripts/python-venv exited 1, its error is above"], said)
        self.assertTrue(files.read_text("/summary").startswith("### Alert backtest: TOOL ERROR"))
        self.assertIn(said[0], files.read_text("/summary"))

    def test_a_captured_command_leaves_its_errors_in_the_step_log(self) -> None:
        code = "import sys; sys.path[:0] = %r; import run_alert_backtest as rab; " % [HERE]
        code += "print(rab.capture(['sh', '-c', 'echo out; echo why >&2; exit 3']))"
        done = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, check=True)
        self.assertEqual(("(3, 'out\\n')\n", "why\n"), (done.stdout, done.stderr))

    def test_over_budget_is_exit_1_and_the_summary_says_so(self) -> None:
        code, files, _, _ = self.run_it(status=1, lines=["FAILED -- 1 problem(s):"])
        self.assertEqual(1, code)
        self.assertTrue(files.read_text("/summary").startswith("### Alert backtest: OVER BUDGET"))

    def test_a_tool_error_is_exit_2_the_summary_says_so_and_no_result_is_offered(self) -> None:
        code, files, _, _ = self.run_it(status=2, lines=["TOOL ERROR -- no usable snapshot"])
        self.assertEqual(2, code)
        summary = files.read_text("/summary")
        self.assertTrue(summary.startswith("### Alert backtest: TOOL ERROR"))
        self.assertIn("TOOL ERROR -- no usable snapshot", summary)
        self.assertIsNone(files.disk.kind("/tmp/r/alert-backtest.json"))

    def test_any_other_status_of_the_tool_is_a_tool_error(self) -> None:
        self.assertEqual(2, self.run_it(status=137, lines=[])[0])

    def test_a_crash_is_exit_2_not_a_verdict(self) -> None:
        def crashes() -> int:
            raise ModuleNotFoundError("No module named 'processes'")
        self.assertEqual(2, rab.crash_is_tool_error(crashes))
        self.assertEqual(0, rab.crash_is_tool_error(lambda: 0))

    def test_a_line_is_flushed_as_it_is_said(self) -> None:
        class Pipe(io.StringIO):
            flushes = 0

            def flush(self) -> None:
                Pipe.flushes += 1
        with contextlib.redirect_stdout(Pipe()) as out:
            rab.say_now("progress")
        self.assertEqual(("progress\n", 1), (out.getvalue(), Pipe.flushes))

    def test_a_log_with_no_headline_still_gets_a_summary(self) -> None:
        self.assertIn("```\n```\n### Against", rab.summary("nothing\n", ""))


if __name__ == "__main__":
    unittest.main()
