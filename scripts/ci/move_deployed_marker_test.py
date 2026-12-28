#!/usr/bin/env python3
"""move_deployed_marker.py around a fake `gh` that answers per call from a scripted list (Main #4166's 403s, 404, 5xx)."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/move_deployed_marker.py")
# FAKE_ANSWERS: one word per call: `ok`, `403`, `404`, `502`; the last repeats.
GH = """
import os
if any("/compare/" in word for word in argv):  # FAKE_COMPARE: the workflow files main has that the target lacks
    out(env.get("FAKE_COMPARE", ""))
    exit(0)
answers = env["FAKE_ANSWERS"].split()
n = int(open("calls").read()) if os.path.exists("calls") else 0
open("calls", "w").write(str(n + 1))
a = answers[min(n, len(answers) - 1)]
if a == "ok":
    out("{}")
    exit(0)
if "-i" in argv:
    out("HTTP/2.0 %s\\nX-Github-Request-Id: C0DE:1234\\nX-Accepted-Github-Permissions: contents=write\\n"
        "X-Ratelimit-Remaining: 4999\\nX-Ratelimit-Resource: core\\n\\n" % a)
err("gh: failed (HTTP %s)" % a)
exit(1)
"""
ENV = {"MARKER_BACKOFF_SECONDS": "0"}


class MoveDeployedMarkerTest(cli_harness.ToolCase):
    TOOL = TOOL

    def move(self, answers: str, compare: str = ""):
        self.fakes.program("gh", GH)
        return self.run_tool("o/r", "refs/tags/deployed-web", "abcdef1234567",
                             env={**ENV, "FAKE_ANSWERS": answers, "FAKE_COMPARE": compare})

    def patches(self):
        return [call for call in self.fakes.calls("gh") if "PATCH" in call]

    def test_a_403_while_main_is_ahead_in_workflow_files_leaves_the_marker_behind(self) -> None:
        # Main #4223: main's tip held a code-reports.yml edit the target lacked; GitHub wanted workflows=write
        done = self.move("403", compare=".github/workflows/code-reports.yml\n")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, len(self.patches()))  # no retry: the refusal holds until the marker's next move
        self.assertIn(["api", "/repos/o/r/compare/abcdef1234567...main", "--jq",
                       '.files[].filename | select(startswith(".github/workflows/"))'], self.fakes.calls("gh"))
        self.assertIn("::warning::deployed-web stays behind abcdef1234: main is ahead in .github/workflows/code-reports.yml",
                      done.stdout)
        self.assertNotIn("::error::", done.stdout)

    def test_a_patch_that_works_is_the_only_call(self) -> None:
        done = self.move("ok")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, len(self.fakes.calls("gh")))
        self.assertIn("/repos/o/r/git/refs/tags/deployed-web", self.fakes.calls("gh")[0])

    def test_a_missing_tag_is_created_without_a_retry(self) -> None:
        done = self.move("404 ok")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(["--method", "POST", "/repos/o/r/git/refs"], self.fakes.calls("gh")[1][1:4])
        self.assertNotIn("::warning::", done.stdout)

    def test_a_403_on_both_calls_is_tried_again_and_the_retry_is_said(self) -> None:
        done = self.move("403 403 ok")  # Main #4166 / #4172: refused twice, the third PATCH moved it
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(3, len(self.patches()))
        self.assertFalse(any("POST" in call for call in self.fakes.calls("gh")))
        self.assertIn("::warning::moving deployed-web to abcdef1234 failed (attempt 1 of 4, HTTP 403 x-github-request-id=C0DE:1234", done.stdout)

    def test_a_5xx_is_tried_again(self) -> None:
        self.assertEqual(0, self.move("502 502 ok").code)

    def test_a_refusal_that_persists_fails_the_step_after_the_attempts(self) -> None:
        done = self.move("403")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(4, len(self.patches()))  # a refused PATCH is no missing ref, so no POST
        self.assertFalse(any("POST" in call for call in self.fakes.calls("gh")))
        self.assertIn("::error::could not move deployed-web to abcdef1234", done.stdout)

    def test_a_refusal_names_what_github_said_about_it(self) -> None:
        done = self.move("403")  # Main #4172: the 403's request id and the permissions it wanted were never logged
        self.assertIn("-i", self.fakes.calls("gh")[0])
        error = [line for line in done.stdout.splitlines() if line.startswith("::error::")][0]
        for said in ("HTTP 403", "x-github-request-id=C0DE:1234", "x-accepted-github-permissions=contents=write",
                     "x-ratelimit-remaining=4999", "x-ratelimit-resource=core"):
            self.assertIn(said, error)

    def test_a_failure_that_is_no_transient_one_is_not_retried(self) -> None:
        done = self.move("422")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(2, len(self.fakes.calls("gh")))


if __name__ == "__main__":
    import unittest
    unittest.main()
