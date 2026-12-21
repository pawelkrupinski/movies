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


class RoutedTest(unittest.TestCase):
    def options(self, *argv: str) -> "tool.Options":
        files = Files.in_memory()
        files.make_directories(os.path.dirname(HERE))
        return tool.parse(list(argv), files) or tool.Options(files, root=HERE, roots=[], constructs="")

    def test_linux_runs_in_the_container_even_with_nothing_selected(self) -> None:
        none, some = tool.Selection([]), tool.Selection([tool.Found("scripts/a_test.py")])
        self.assertEqual([tool.Route.LINUX, tool.Route.LINUX], [tool.route_of(self.options("--linux", "x"), c) for c in (none, some)])

    def test_otherwise_nothing_selected_is_said_and_something_runs_here(self) -> None:
        options = self.options("--list")
        self.assertEqual([tool.Route.NOTHING, tool.Route.HERE],
                         [tool.route_of(options, tool.Selection(t)) for t in ([], [tool.Found("scripts/a_test.py")])])

    def test_a_python_test_among_the_selected_is_what_asks_for_the_floor(self) -> None:
        self.assertEqual([True, False], [tool.runs_python([tool.Found("a.sh"), tool.Found("scripts/b_test.py")]),
                                         tool.runs_python([tool.Found("a.sh")])])
        self.assertEqual(["scripts/a_test.py"], tool.paths_of(tool.Selection([tool.Found("scripts/a_test.py")])))

    def test_reading_stops_at_help_and_reads_each_word_before_it(self) -> None:
        options = self.options("--list")
        self.assertEqual((False, True), (tool.read_words(options, ["--jobs", "3", "filter"]), tool.read_words(options, ["--jobs", "3", "--help", "--bogus"])))
        self.assertEqual("3", options.jobs)


if __name__ == "__main__":
    unittest.main()
