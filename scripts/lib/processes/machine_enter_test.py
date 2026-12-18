#!/usr/bin/env python3
"""machine.enter: the process's working directory becomes the directory given (the tools' composition roots enter the repository root once)."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from processes import machine  # noqa: E402


class EnterTest(unittest.TestCase):
    def test_enter_changes_the_working_directory_and_relative_paths_follow(self) -> None:
        before = os.getcwd()
        with tempfile.TemporaryDirectory() as directory:
            try:
                machine.enter(directory)
                self.assertEqual(os.path.realpath(directory), os.path.realpath(machine.working_directory()))
            finally:
                os.chdir(before)
        self.assertEqual(before, os.getcwd())

    def test_replace_runs_the_program_with_exactly_the_environment_given_and_from_the_directory_given(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            code = ("import sys; sys.path.insert(0, sys.argv[1]); from processes import machine; "
                    "machine.replace(['sh', '-c', 'echo \"$ONLY:$PWD:${HOME-unset}\"'], cwd=sys.argv[2], "
                    "env={'ONLY': 'yes', 'PATH': '/bin:/usr/bin'})")
            done = subprocess.run([sys.executable, "-c", code, os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
                                   directory], capture_output=True, text=True)
            only, where, home = done.stdout.strip().split(":")
            self.assertEqual(("yes", os.path.realpath(directory), "unset"), (only, os.path.realpath(where), home))


if __name__ == "__main__":
    unittest.main()
