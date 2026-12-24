#!/usr/bin/env python3
"""tool_cli.py: a tool's `say` prints `<tool>: <line>` on stderr, never on stdout (the tool's output)."""
from __future__ import annotations

import io
import os
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from cli import tool_cli  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class SayTest(unittest.TestCase):
    def test_say_prefixes_the_tool_on_stderr(self) -> None:
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            say = tool_cli.say_as("ci-wait")
            say("run 7 queued")
            say("run 7 green")
        self.assertEqual(("", "ci-wait: run 7 queued\nci-wait: run 7 green\n"), (out.getvalue(), err.getvalue()))


class ReadOrHelpTest(unittest.TestCase):
    DOC = "Title line.\n\nthe body"

    def read(self, argv):
        def read(words):
            if words == ["--help"]:
                return None
            if words == ["bad"]:
                raise ValueError("no such option")
            return list(words)
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            result = tool_cli.read_or_help("tool", self.DOC, read, argv, (ValueError,))
        return result, out.getvalue(), err.getvalue()

    def test_options_go_on_without_output(self) -> None:
        self.assertEqual((((["a"]), None), "", ""), self.read(["a"]))

    def test_help_prints_the_body_and_exits_0(self) -> None:
        self.assertEqual(((None, 0), "the body\n", ""), self.read(["--help"]))

    def test_a_refused_line_says_its_error_and_exits_2(self) -> None:
        self.assertEqual(((None, 2), "", "tool: no such option\n"), self.read(["bad"]))


class DocOrExitTest(unittest.TestCase):
    @staticmethod
    def read(argv: list[str]) -> str | None:
        return argv[0] if argv else None

    def test_help_prints_the_doc_and_exits_0_a_refused_line_prints_it_on_stderr_and_exits_2(self) -> None:
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            self.assertEqual((None, 0), tool_cli.doc_or_exit("the doc", self.read, ["--help"]))
            self.assertEqual((None, 2), tool_cli.doc_or_exit("the doc", self.read, []))
            self.assertEqual(("go", None), tool_cli.doc_or_exit("the doc", self.read, ["go"]))
        self.assertEqual(("the doc\n", "the doc\n"), (out.getvalue(), err.getvalue()))


class HelpAskedTest(unittest.TestCase):
    def asked(self, argv):
        out = io.StringIO()
        files = Files.in_memory()
        files.write_text("/tool", "#!/bin/sh\n# Purpose: does it\n# More words.\n\nset -e\n")
        with redirect_stdout(out):
            return tool_cli.help_asked(argv, "/tool", files), out.getvalue()

    def test_a_first_word_of_dash_h_or_help_prints_the_header_as_the_usage(self) -> None:
        for flag in ("-h", "--help"):
            asked, text = self.asked([flag, "ignored"])
            self.assertEqual((True, "Purpose: does it\nMore words.\n"), (asked, text))

    def test_anything_else_prints_nothing(self) -> None:
        self.assertEqual((False, ""), self.asked(["--install"]))
        self.assertEqual((False, ""), self.asked([]))
        self.assertEqual((False, ""), self.asked(["x", "--help"]))


class ParseCallTest(unittest.TestCase):
    def call(self, parse):
        err = io.StringIO()
        with redirect_stderr(err):
            return tool_cli.parse_call("t", "usage\n", parse), err.getvalue()

    def test_a_parsed_call_has_no_exit(self) -> None:
        self.assertEqual(((None, 5), ""), self.call(lambda: 5))

    def test_help_ends_the_run_with_exit_0(self) -> None:
        self.assertEqual(((0, None), ""), self.call(lambda: None))

    def test_a_wrong_call_is_a_usage_failure_exit_2(self) -> None:
        def wrong():
            raise tool_cli.UsageError("--x needs a value")
        self.assertEqual(((2, None), "t: --x needs a value\nt: see t --help\n"), self.call(wrong))

    def test_a_refused_call_says_its_line_and_usage_exit_2(self) -> None:
        def refuse():
            raise tool_cli.Refused("no", with_usage=True)
        self.assertEqual(((2, None), "no\nusage\n"), self.call(refuse))


class UsageOfTest(unittest.TestCase):
    def test_the_header_after_the_shebang_loses_its_markers_and_a_leading_blank_line(self) -> None:
        self.assertEqual("Purpose: x\n\nmore\n", tool_cli.usage_of("#!/bin/sh\n#\n# Purpose: x\n#\n# more\nset -e\n# not header\n"))

    def test_a_tool_with_no_header_has_an_empty_usage(self) -> None:
        self.assertEqual("\n", tool_cli.usage_of("#!/bin/sh\nset -e\n"))


if __name__ == "__main__":
    unittest.main()
