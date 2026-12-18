"""scripts/run-script-tests' settled options: which flag combinations it refuses and what --paths and a bare --linux imply.
Run: python3 scripts/run_script_tests_settled_test.py"""
from __future__ import annotations

import dataclasses
import os
import sys
import unittest
from importlib.machinery import SourceFileLoader
from importlib.util import module_from_spec, spec_from_loader

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(HERE, "lib"), HERE]
LOADER = SourceFileLoader("run_script_tests", os.path.join(HERE, "run-script-tests"))
SPEC = spec_from_loader("run_script_tests", LOADER)
assert SPEC is not None
tool = module_from_spec(SPEC)
sys.modules["run_script_tests"] = tool
LOADER.exec_module(tool)
from seams.tool_files import Files  # noqa: E402


class SettledTest(unittest.TestCase):
    def options(self, **over: object) -> "tool.Options":
        files = Files.in_memory()
        files.make_directories(os.path.dirname(HERE))  # the checkout root --root's default names
        return dataclasses.replace(tool.parse(["--list"], files) or tool.Options(files, root=HERE, roots=[], constructs=""), **over)

    def test_paths_name_their_own_changed_and_only_list(self) -> None:
        self.assertEqual("(the paths in p.txt)", tool.settled(self.options(paths="p.txt", list=True)).changed)
        with self.assertRaisesRegex(tool.Usage, "--paths only lists"):
            tool.settled(self.options(paths="p.txt", list=False))

    def test_a_bare_linux_run_takes_the_tests_the_pre_push_hook_would_run(self) -> None:
        self.assertEqual("origin/main", tool.settled(self.options(linux=True, filters=[], changed="", tag="")).changed)
        self.assertEqual("", tool.settled(self.options(linux=True, filters=["x"], changed="", tag="")).changed)

    def test_counts_must_be_digits_and_stress_runs_here(self) -> None:
        with self.assertRaisesRegex(tool.Usage, "--stress takes a count"):
            tool.settled(self.options(stress="x"))
        with self.assertRaisesRegex(tool.Usage, "--stress runs here"):
            tool.settled(self.options(stress="2", linux=True))
        with self.assertRaisesRegex(tool.Usage, "--jobs, --timeout and --stall take a count"):
            tool.settled(self.options(jobs="x"))


if __name__ == "__main__":
    unittest.main()
