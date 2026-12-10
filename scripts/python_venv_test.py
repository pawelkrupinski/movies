#!/usr/bin/env python3
"""scripts/python-venv, black-box: the directory of a python3 that imports <module> -- the PATH's own when it does, else a
pinned venv of <requirements.txt> built once under $KINOWO_PYTHON_VENVS, keyed by the lock's hash and the python's
version, and reused. The venv is really built (ensurepip, pip), offline: the lock names a wheel this test writes into a
--find-links directory. Passed unchanged on the bash tool and on its Python rewrite.
Run: python3 scripts/python_venv_test.py"""
from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import sys
import unittest
import zipfile

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from harness.cli_harness import ToolCase  # noqa: E402

MODULE = "kvspec_module"
HEADER = "Purpose: Prints a directory whose python3 imports <module>, from a pinned venv of <requirements.txt> built once and reused"


def write_wheel(directory: str) -> None:
    """A pure-Python wheel of MODULE 1.0 (a zip of the module and its dist-info), installable with no index."""
    os.makedirs(directory, exist_ok=True)
    info = f"{MODULE}-1.0.dist-info"
    files = {f"{MODULE}.py": "VALUE = 7\n",
             f"{info}/METADATA": f"Metadata-Version: 2.1\nName: {MODULE}\nVersion: 1.0\n",
             f"{info}/WHEEL": "Wheel-Version: 1.0\nGenerator: spec\nRoot-Is-Purelib: true\nTag: py3-none-any\n",
             f"{info}/RECORD": ""}
    with zipfile.ZipFile(os.path.join(directory, f"{MODULE}-1.0-py3-none-any.whl"), "w") as wheel:
        for name, text in files.items():
            wheel.writestr(name, text)


class PythonVenvTest(ToolCase):
    TOOL = cli_harness.tool_path("scripts/python-venv")

    def setUp(self) -> None:
        super().setUp()
        self.venvs = self.path("venvs")
        write_wheel(self.path("wheels"))
        self.lock = self.write("good.txt", f"--no-index\n--find-links {self.path('wheels')}\n{MODULE}==1.0\n")
        self.bad = self.write("bad.txt", f"--no-index\n--find-links {self.path('wheels')}\nnot_a_package_spec==9\n")

    def venv(self, *args: str, extra=None):
        env = {"KINOWO_PYTHON_VENVS": self.venvs, "PIP_NO_INPUT": "1", "PIP_DISABLE_PIP_VERSION_CHECK": "1", **(extra or {})}
        return self.run_tool(*args, env=env)

    def python_path_bin(self) -> str:
        found = shutil.which("python3", path=self.env()["PATH"])
        assert found is not None
        return os.path.dirname(found)

    def key_for(self, lock: str) -> str:
        """The venv's directory name: the python's version and the first 12 hex of git's blob hash of version + lock."""
        version = subprocess.run(["python3", "-c", "import sys; print('%d.%d' % sys.version_info[:2])"], capture_output=True,
                                 text=True, env=self.env()).stdout.strip()
        with open(lock, "rb") as f:
            data = f"{version}\n".encode() + f.read()
        return f"py{version}-" + hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest()[:12]

    def test_help_prints_its_header_as_the_usage(self):
        for flag in ("-h", "--help"):
            done = self.venv(flag)
            self.assertEqual(0, done.code, done.output)
            self.assertTrue(done.stdout.startswith(HEADER + "\n"), done.stdout)
            self.assertIn("  scripts/python-venv scripts/pyyaml-requirements.txt yaml        # -> ~/.cache/kinowo-python-venvs/<key>/bin\n", done.stdout)
            self.assertTrue(done.stdout.endswith("Exit 0 with the directory; 1 when the venv cannot be built (no network, no wheel and no compiler), the pip log's tail\non stderr; 2 on a usage error.\n"))
            self.assertEqual("", done.stderr)

    def test_wrong_arguments_are_a_usage_error(self):
        for args in ([], ["one"], ["one", "two", "three"]):
            done = self.venv(*args)
            self.assertEqual((2, ""), (done.code, done.stdout), done.output)
            self.assertEqual("python-venv: usage: python-venv <requirements.txt> <module>\npython-venv: see python-venv --help\n", done.stderr)

    def test_a_missing_requirements_file_is_a_usage_error(self):
        done = self.venv("/nonexistent/requirements.txt", "yaml")
        self.assertEqual((2, ""), (done.code, done.stdout))
        self.assertEqual("python-venv: no requirements file: /nonexistent/requirements.txt\npython-venv: see python-venv --help\n", done.stderr)

    def test_a_python_that_imports_the_module_already_is_used_as_it_is(self):
        done = self.venv(self.lock, "json")
        self.assertEqual((0, self.python_path_bin() + "\n", ""), (done.code, done.stdout, done.stderr))
        self.assertFalse(os.path.exists(self.venvs), "no venv is built")

    def test_a_venv_is_built_once_keyed_by_the_lock_and_reused(self):
        first = self.venv(self.lock, MODULE)
        venv = os.path.join(self.venvs, self.key_for(self.lock))
        self.assertEqual((0, f"{venv}/bin\n"), (first.code, first.stdout), first.output)
        self.assertEqual(f"python-venv: building the pinned {MODULE} venv (once) at {venv}\n", first.stderr)
        imported = subprocess.run([f"{venv}/bin/python3", "-c", f"import {MODULE}; print({MODULE}.VALUE)"], capture_output=True, text=True)
        self.assertEqual("7\n", imported.stdout, imported.stderr)
        self.assertEqual([self.key_for(self.lock)], sorted(os.listdir(self.venvs)), "no build directory is left")
        second = self.venv(self.lock, MODULE)
        self.assertEqual((0, f"{venv}/bin\n", ""), (second.code, second.stdout, second.stderr))

    def test_a_relative_requirements_file_is_read_from_where_the_tool_runs(self):
        # Every caller in the repository names it so (scripts/pyyaml-requirements.txt): Alert backtest #75.
        done = self.venv("good.txt", MODULE)
        self.assertEqual((0, f"{os.path.join(self.venvs, self.key_for(self.lock))}/bin\n"), (done.code, done.stdout), done.output)

    def test_a_venv_that_no_longer_imports_the_module_is_built_again(self):
        venv = os.path.join(self.venvs, self.key_for(self.lock))
        stale = os.path.join(venv, "bin", "python3")
        os.makedirs(os.path.dirname(stale))
        with open(stale, "w") as f:
            f.write("#!/bin/sh\nexit 1\n")
        os.chmod(stale, 0o755)
        done = self.venv(self.lock, MODULE)
        self.assertEqual((0, f"{venv}/bin\n"), (done.code, done.stdout), done.output)
        self.assertEqual(0, subprocess.run([f"{venv}/bin/python3", "-c", f"import {MODULE}"]).returncode)

    def test_a_venv_that_cannot_be_built_says_why_and_leaves_nothing_behind(self):
        done = self.venv(self.bad, MODULE)
        version = self.key_for(self.bad).split("-")[0][2:]
        self.assertEqual((1, ""), (done.code, done.stdout))
        self.assertIn(f"python-venv: could not build the {MODULE} venv (python {version}, {self.bad}): fix the error above and run scripts/python-venv {self.bad} {MODULE} again\n", done.stderr)
        self.assertIn("not_a_package_spec", done.stderr, "the pip log's tail comes first")
        self.assertEqual([], os.listdir(self.venvs), "no half-built venv or build directory is left")

    def test_the_command_a_failure_says_to_rerun_can_be_named(self):
        done = self.venv(self.bad, MODULE, extra={"PYTHON_VENV_RERUN": "scripts/the-caller"})
        self.assertEqual(1, done.code)
        self.assertTrue(done.stderr.rstrip().endswith("and run scripts/the-caller again"), done.stderr)


if __name__ == "__main__":
    unittest.main()
