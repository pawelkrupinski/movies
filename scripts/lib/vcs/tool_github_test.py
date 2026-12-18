#!/usr/bin/env python3
"""tool_github.py: every gh call bounded (the runner given the timeout); `read` None for a failed call, never an empty
answer; gh's stderr passed on unless quiet; `download` one asset to its path, False when absent or failed; `asset_names` the listing or None; `fetch_gzipped` a
whole gzip unpacked, False otherwise."""
from __future__ import annotations

import contextlib
import gzip
import io
import os
import sys
import tempfile
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from seams.tool_files import Files  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402


class FakeRunner:
    """Answers each gh call with `code`, writing the downloaded file when asked to succeed."""

    def __init__(self, code: int, stdout: str = "", stderr: str = "") -> None:
        self.code, self.stdout, self.stderr = code, stdout, stderr
        self.commands: List[tool_process.Command] = []

    def run(self, command: tool_process.Command) -> int:
        return self.capture(command).code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.commands.append(command)
        argv = list(command.argv)
        if self.code == 0 and "-O" in argv:
            open(argv[argv.index("-O") + 1], "w").close()
        return tool_process.Captured(self.code, self.stdout, self.stderr)


class GitHubTest(unittest.TestCase):
    def test_read_answers_or_none_and_is_bounded(self) -> None:
        runner = FakeRunner(0, "abc\n")
        self.assertEqual("abc\n", tool_github.GitHub(runner, {}, Files.in_memory()).read(["api", "x"], timeout=7))
        self.assertEqual((["gh", "api", "x"], 7), (list(runner.commands[0].argv), runner.commands[0].timeout))
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            self.assertIsNone(tool_github.GitHub(FakeRunner(1, "", "HTTP 502\n"), {}, Files.in_memory()).read(["api", "x"], timeout=7))
        self.assertEqual("HTTP 502\n", err.getvalue())
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            self.assertFalse(tool_github.GitHub(FakeRunner(1, "", "HTTP 502\n"), {}, Files.in_memory()).succeeds(["api", "x"], timeout=7))
        self.assertEqual("", err.getvalue(), "succeeds is quiet by default")

    def test_json_parses_the_answer_and_is_none_for_a_failure_or_no_json(self) -> None:
        self.assertEqual({"a": 1}, tool_github.GitHub(FakeRunner(0, '{"a": 1}'), {}, Files.in_memory()).json(["api", "x"], 7, quiet=True))
        self.assertIsNone(tool_github.GitHub(FakeRunner(1, '{"a": 1}'), {}, Files.in_memory()).json(["api", "x"], 7, quiet=True))
        self.assertIsNone(tool_github.GitHub(FakeRunner(0, "<html>"), {}, Files.in_memory()).json(["api", "x"], 7, quiet=True))

    def test_call_passes_stdin_on(self) -> None:
        runner = FakeRunner(0)
        tool_github.GitHub(runner, {}, Files.in_memory()).call(["issue", "create", "-F", "-"], 7, input="body")
        tool_github.GitHub(runner, {}, Files.in_memory()).call(["api", "x"], 7, closed_stdin=True)
        self.assertEqual(("body", False, None, True), (runner.commands[0].input, runner.commands[0].closed_stdin,
                                                      runner.commands[1].input, runner.commands[1].closed_stdin))

    def test_here_runs_the_gh_the_environment_names(self) -> None:
        os.environ["KINOWO_GH"] = "/fake/gh"
        try:
            self.assertEqual("/fake/gh", tool_github.GitHub.here(Files.in_memory()).gh)
        finally:
            del os.environ["KINOWO_GH"]

    def test_download_says_whether_the_asset_is_there(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            dest = os.path.join(d, "sub", "a.gz")
            runner = FakeRunner(0)
            self.assertTrue(tool_github.GitHub(runner, {}, Files.here()).download("store", "a.gz", dest, timeout=9))
            self.assertEqual(["gh", "release", "download", "store", "-p", "a.gz", "-O", dest, "--clobber"],
                             list(runner.commands[0].argv))
            self.assertFalse(tool_github.GitHub(FakeRunner(1), {}, Files.here()).download("store", "b.gz", os.path.join(d, "b"), 9))

    def test_asset_names_are_the_listed_lines_or_none(self) -> None:
        runner = FakeRunner(0, "a.gz\nb.tsv\n\n")
        self.assertEqual(["a.gz", "b.tsv"], tool_github.GitHub(runner, {}, Files.in_memory()).asset_names("store", timeout=5))
        self.assertEqual((["gh", "release", "view", "store", "--json", "assets", "--jq", ".assets[].name"], 5),
                         (list(runner.commands[0].argv), runner.commands[0].timeout))
        self.assertEqual([], tool_github.GitHub(FakeRunner(0, ""), {}, Files.in_memory()).asset_names("store", timeout=5))
        self.assertIsNone(tool_github.GitHub(FakeRunner(1), {}, Files.in_memory()).asset_names("store", timeout=5, quiet=True))

    def test_fetch_gzipped_unpacks_a_whole_gzip_only(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "result.tsv")

            class Packing(FakeRunner):
                def __init__(self, payload: bytes) -> None:
                    super().__init__(0)
                    self.payload = payload

                def capture(self, command: tool_process.Command) -> tool_process.Captured:
                    argv = list(command.argv)
                    with open(argv[argv.index("-O") + 1], "wb") as f:
                        f.write(self.payload)
                    return tool_process.Captured(0, "", "")

            whole = gzip.compress(b"row\n")
            self.assertTrue(tool_github.GitHub(Packing(whole), {}, Files.here()).fetch_gzipped("store", "r.gz", path, timeout=9))
            self.assertEqual((b"row\n", False), (open(path, "rb").read(), os.path.exists(path + ".gz")))
            for failing in (Packing(gzip.compress(b"x" * 100000)[:-6]), Packing(gzip.compress(b"")), FakeRunner(1)):
                self.assertFalse(tool_github.GitHub(failing, {}, Files.here()).fetch_gzipped("store", "r.gz", path, 9),
                                 "a truncated or empty gzip is no result, never an EOFError")
                self.assertEqual((b"row\n", ["result.tsv"]), (open(path, "rb").read(), os.listdir(d)),
                                 "a failed fetch leaves the earlier result whole, and no .gz or temporary behind")


if __name__ == "__main__":
    unittest.main()
