#!/usr/bin/env python3
"""identity_capture's classpath step over an in-memory disk and a scripted runner: a compile that fails says its log, a
classpath without IdentityCapture.class is refused, a good one is kept in the work directory."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import identity_capture  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

CLASSES = "/work/worker/target/scala-3/test-classes"


class ScriptedRunner:
    """sbt answers `code`; the classpath line is read off the log by the shell function, answered as `line`."""

    def __init__(self, code: int, line: str) -> None:
        self.code, self.line = code, line
        self.ran: List[str] = []

    def run(self, command: tool_process.Command) -> int:
        self.ran.append(command.argv[0])
        return self.code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, self.line, "")


class ClasspathTest(unittest.TestCase):
    def capture(self, files: Files, code: int, line: str) -> identity_capture.Capture:
        capture = identity_capture.Capture(identity_capture.Options(), {}, ScriptedRunner(code, line), files)
        capture.work = "/work/out"
        return capture

    def test_a_failed_compile_says_its_log(self) -> None:
        files = Files.in_memory()
        files.write_text("out/sbt.log", "boom\n")
        err = io.StringIO()
        with contextlib.redirect_stderr(err), contextlib.redirect_stdout(io.StringIO()):
            self.assertIsNone(self.capture(files, 1, "").classpath())
        self.assertIn("boom", err.getvalue())

    def test_a_classpath_without_the_capture_class_is_refused_and_a_good_one_kept(self) -> None:
        files = Files.in_memory()
        files.write_text("out/sbt.log", "log\n")
        with contextlib.redirect_stderr(io.StringIO()), contextlib.redirect_stdout(io.StringIO()):
            self.assertIsNone(self.capture(files, 0, CLASSES).classpath())
            files.write_text("worker/target/scala-3/test-classes/scripts/IdentityCapture.class", "")
            self.assertEqual(CLASSES, self.capture(files, 0, CLASSES).classpath())
        self.assertEqual(CLASSES + "\n", files.read_text("out/classpath"))


if __name__ == "__main__":
    unittest.main()
