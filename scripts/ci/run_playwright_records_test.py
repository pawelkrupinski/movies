"""run_playwright_records.py's cases, on a process seam that records and answers by script."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_playwright_records as rpr  # noqa: E402

Call = Tuple[List[str], Optional[str], Dict[str, str]]


class Processes:
    def __init__(self, failing: Sequence[int] = ()) -> None:
        self.failing = set(failing)
        self.calls: List[Call] = []
        self.log: List[str] = []

    def __call__(self, argv: Sequence[str], cwd: Optional[str], extra: Mapping[str, str]) -> int:
        self.calls.append((list(argv), cwd, dict(extra)))
        playwright = [c for c in self.calls if c[0][0] == "npx"]
        return 1 if argv[0] == "npx" and len(playwright) in self.failing else 0


def run(text: str, extra: str = "", failing: Sequence[int] = ()) -> Tuple[int, Processes]:
    processes = Processes(failing)
    status = rpr.run_records({"PW_RUNS": text, "PW_EXTRA": extra}, processes, processes.log.append)
    return status, processes


class RecordsTest(unittest.TestCase):
    def test_fields_are_trimmed_and_blank_or_projectless_lines_skipped(self) -> None:
        self.assertEqual([["a", "g", "", "1/2"], ["b", "", "", ""]],
                         rpr.records("  a ; g ;; 1/2 \n\n ; only-grep\nb"))

    def test_a_comma_list_of_projects_is_one_flag_each(self) -> None:
        self.assertEqual(["npx", "playwright", "test", "--project", "x", "--project", "y"],
                         rpr.command(["x,y", "", "", ""], ""))

    def test_grep_invert_is_left_off_when_empty_and_the_rest_is_added_in_order(self) -> None:
        self.assertEqual(["npx", "playwright", "test", "--project", "p", "--grep", "a|b", "--shard", "1/3"],
                         rpr.command(["p", "a|b", "", "1/3"], ""))
        self.assertEqual(["--grep-invert", "axe-core|@agnostic", "--grep", "g"],
                         rpr.command(["p", "g", "axe-core|@agnostic", ""], "")[5:9])

    def test_extra_arguments_come_last_split_like_shell_words(self) -> None:
        self.assertEqual(["--repeat-each", "5", "--reporter", "a b"],
                         rpr.command(["p", "", "", ""], "--repeat-each 5 --reporter 'a b'")[-4:])

    def test_each_record_has_its_own_reports_and_a_group(self) -> None:
        status, p = run("one ; g\ntwo", "--x")
        self.assertEqual(0, status)
        self.assertEqual([("page-tests-playwright", {"PLAYWRIGHT_JUNIT_OUTPUT_NAME": "reports/junit-1.xml",
                                                      "PLAYWRIGHT_HTML_OUTPUT_DIR": "reports/html-1"}),
                          ("page-tests-playwright", {"PLAYWRIGHT_JUNIT_OUTPUT_NAME": "reports/junit-2.xml",
                                                      "PLAYWRIGHT_HTML_OUTPUT_DIR": "reports/html-2"})],
                         [(cwd, extra) for _, cwd, extra in p.calls])
        self.assertEqual(["::group::playwright run 1 — project=one grep=g grep-invert= shard=", "::endgroup::",
                          "::group::playwright run 2 — project=two grep= grep-invert= shard=", "::endgroup::"], p.log)

    def test_a_failed_record_keeps_its_results_and_does_not_stop_the_next(self) -> None:
        status, p = run("one\ntwo", failing=[1])
        self.assertEqual(1, status)
        self.assertEqual(["npx", "cp", "npx"], [argv[0] for argv, _, _ in p.calls])
        self.assertEqual(["cp", "-R", "test-results", "reports/test-results-1"], p.calls[1][0])

    def test_no_records_is_a_pass(self) -> None:
        self.assertEqual((0, []), (run("\n \n")[0], run("")[1].calls))


if __name__ == "__main__":
    unittest.main()
