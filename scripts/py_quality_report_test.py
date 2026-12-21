#!/usr/bin/env python3
"""scripts/py-quality-report, movies' entry to the shared library's Python quality and typing gates (scripts/py_quality_report.py):
`--check` runs BOTH gates and the worse status wins, `--paths` reaches the typing gate alone, `--update` writes both baselines;
and, black-box over a scratch checkout through the library's quality gate with the registry's `python-strict-files` command pointing
at `--strict-files`: a migrated tool's new file past a limit is refused even when its row is recorded (an old file the tool calls
keeps its row), a migration base the clone lacks is exit 2, and the strict files are the tool's own and the new ones it reaches."""
from __future__ import annotations

import argparse
import os
import sys
import unittest
from typing import List
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import py_quality_report  # noqa: E402
from harness import cli_harness  # noqa: E402

ROOT = os.path.dirname(HERE)
ENTRY = os.path.join(HERE, "py_quality_report.py")
SIMPLE = "def f(x):\n    return x\n"
HAIRY = """def hairy(x):
    if x:
        for i in x:
            if i and x or i:
                pass
            elif i:
                pass
            else:
                pass
    try:
        pass
    except ValueError:
        pass
    return 1 if x else 2
"""
REGISTRY = "\n".join([
    "setting\tpython-roots\tscripts", "setting\tpython-library\tscripts/lib", "setting\tpython-extensionless\tyes",
    "setting\tdesign-rules\ttest/resources/design-rules.tsv", "setting\tquality-baseline\ttest/resources/py-quality-baseline.tsv",
    "setting\tquality-exceptions\ttest/resources/quality-exceptions.tsv",
    f"setting\tpython-strict-files\tpython3 -B {ENTRY} --strict-files --root .", ""])


def arguments(*words: str) -> argparse.Namespace:
    return py_quality_report.parser().parse_args(list(words))


class Calls:
    """The two gates' `main`, recorded: each answers the status it is given."""

    def __init__(self, quality: int, types: int) -> None:
        self.quality, self.types = quality, types
        self.seen: List[List[str]] = []

    def quality_main(self, argv: List[str]) -> int:
        self.seen.append(["quality", *argv])
        return self.quality

    def types_main(self, argv: List[str]) -> int:
        self.seen.append(["types", *argv])
        return self.types


class EntryTest(unittest.TestCase):
    def run_with(self, calls: Calls, *words: str) -> int:
        with mock.patch.object(py_quality_report.py_quality, "main", calls.quality_main), \
                mock.patch.object(py_quality_report.py_types, "main", calls.types_main):
            return py_quality_report.COMMANDS[arguments(*words).action](arguments(*words), None)  # type: ignore[arg-type]

    def test_check_runs_both_gates_and_the_worse_status_wins_whichever_is_worse(self) -> None:
        for quality, types, expected in ((0, 0, 0), (1, 0, 1), (0, 1, 1), (2, 1, 2), (1, 2, 2)):
            calls = Calls(quality, types)
            self.assertEqual(expected, self.run_with(calls, "--check", "--root", "/r"), (quality, types))
            self.assertEqual(["quality", "types"], [call[0] for call in calls.seen])

    def test_the_ranges_reach_both_gates_and_the_paths_file_only_the_typing_gate(self) -> None:
        calls = Calls(0, 0)
        self.run_with(calls, "--check", "--root", "/r", "--range", "a..b", "--range", "c..d", "--paths", "/p.txt")
        quality, types = calls.seen
        self.assertEqual(["quality", "check", "--root", "/r", "--range", "a..b", "--range", "c..d"], quality)
        self.assertEqual(["types", "check", "--root", "/r", "--range", "a..b", "--range", "c..d", "--paths", "/p.txt"], types)

    def test_update_writes_both_baselines_and_the_plain_report_is_the_quality_gates(self) -> None:
        calls = Calls(0, 0)
        self.run_with(calls, "--update", "--root", "/r")
        self.assertEqual([["quality", "update", "--root", "/r"], ["types", "update", "--root", "/r"]], calls.seen)
        calls = Calls(0, 0)
        self.run_with(calls, "--root", "/r")
        self.assertEqual([["quality", "report", "--root", "/r"]], calls.seen)


class StrictFilesTest(cli_harness.ToolCase):
    """The migrated tools (scripts/ratchets_lib/migrated.py) through the library's quality gate, in a scratch checkout."""

    def setUp(self) -> None:
        super().setUp()
        self.root = self.repo("checkout")
        self.write("checkout/ratchets.tsv", REGISTRY)
        self.write("checkout/scripts/ci/plain.py", SIMPLE)
        self.write("checkout/test/resources/design-rules.tsv", "")
        self.write("checkout/test/resources/quality-exceptions.tsv", "")
        self.library = {"PYTHONPATH": os.path.join(ROOT, "vendor", "ratchets", "python")}
        self.commit("base")

    def commit(self, message: str) -> str:
        self.git(self.root, "add", "-A")
        self.git(self.root, "commit", "-qm", message)
        return self.git(self.root, "rev-parse", "HEAD").strip()

    def gate(self, *args: str) -> cli_harness.Done:
        return cli_harness.run_bounded([sys.executable, "-B", "-m", "ratchets.py_quality", *args, "--root", self.root],
                                       env=cli_harness.isolated_env(os.environ, self.library), cwd=self.root, stdin=None)

    def baseline(self) -> str:
        return self.read("checkout/test/resources/py-quality-baseline.tsv")

    def migrate(self, base: str) -> None:
        self.write("checkout/scripts/shell-py-progress/migrate-tools.tsv", f"# its base {base}\n1\tscripts/tool\t\n")
        self.write("checkout/scripts/tool", '#!/bin/sh\nexec python3 "$(dirname "$0")/tool_cli.py" "$@"\n')
        self.write("checkout/scripts/tool_cli.py", "import old\nimport tool_part\n")
        self.write("checkout/scripts/tool_part.py", HAIRY.replace("hairy", "part"))

    def test_a_migrated_tools_row_is_refused_even_recorded_and_an_old_files_row_is_kept(self) -> None:
        self.write("checkout/scripts/old.py", HAIRY)
        self.commit("old code")
        done = self.gate("update")
        self.assertEqual(0, done.code, done.output)
        base = self.commit("the old code, frozen")
        self.migrate(base)
        self.write("checkout/test/resources/py-quality-baseline.tsv", self.baseline() + "cognitive\tscripts/tool_part.py:part\t12\n")
        self.commit("a migrated tool past a limit")
        done = self.gate("check", "--range", f"{base}..HEAD")
        self.assertEqual(1, done.code, done.output)
        refused = done.output.split("where no row is admitted:", 1)[1]
        self.assertIn("cognitive scripts/tool_part.py:part: 12, past the limit 10", refused)
        self.assertIn("python-strict-files", refused)
        self.assertNotIn("old.py", refused)  # not new: the tool's old code keeps its row
        self.write("checkout/scripts/tool_part.py", SIMPLE)
        self.assertEqual(0, self.gate("update").code)
        self.commit("split")
        self.assertEqual(0, self.gate("check").code, self.gate("check").output)

    def test_the_strict_files_are_the_tools_own_and_the_new_files_it_reaches_never_the_old_code_it_calls(self) -> None:
        self.write("checkout/scripts/old.py", SIMPLE)
        base = self.commit("old code")
        self.migrate(base)
        self.commit("the migrated tool")
        done = cli_harness.run_bounded([sys.executable, "-B", ENTRY, "--strict-files", "--root", self.root],
                                       env=cli_harness.isolated_env(os.environ, {}), cwd=self.root, stdin=None)
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(["scripts/tool", "scripts/tool_cli.py", "scripts/tool_part.py"], done.stdout.split())

    def test_a_migration_base_the_clone_lacks_is_an_error_never_a_pass(self) -> None:
        self.write("checkout/scripts/shell-py-progress/migrate-tools.tsv", "# its base 0123456789abc\n1\tscripts/tool\t\n")
        self.commit("a list with an unknown base")
        done = self.gate("check")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("the migration base 0123456789abc", done.output)


if __name__ == "__main__":
    unittest.main()
