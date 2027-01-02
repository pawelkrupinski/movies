"""script_tests_passed.py over an in-memory disk: what a test's key covers (its tool, what that sources, a file it
names, a glob it declares, the runner, the toolchain), and the store's record/skip/prune.
Run: python3 scripts/lib/script_tests/script_tests_passed_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests import script_tests_passed as passed  # noqa: E402
from script_tests.select import script_tests_changed as changes  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ROOT = "/repo"
TEST = "scripts/tool-test.sh"
TREE: Dict[str, str] = {
    TEST: "#!/usr/bin/env bash\n# script-test-reads: data/*.tsv\n./tool.sh conf.json\n",
    "scripts/tool.sh": ". ./helper.sh\n",
    "scripts/helper.sh": "echo helper\n",
    "scripts/run-script-tests": "runner\n",
    "data/rows.tsv": "a\n",
    "conf.json": "{}\n",
    "app/Main.scala": "object Main\n",
}


def checkout() -> Files:
    files = Files.in_memory(ROOT)
    for path, text in TREE.items():
        files.write_text(path, text)
    return files


def ledger(files: Files, stamp: str = "python 3", now: float = 0.0) -> passed.Ledger:
    paths: List[str] = sorted(TREE)
    index = changes.Index([p for p in paths if changes.SCRIPT.search(p) and p.startswith("scripts/")])
    inputs = passed.Inputs(files, ROOT, paths, changes.Derived(files, ROOT, index, [TEST]), [TEST])
    return passed.Ledger(passed.Passed(files, "/store"), lambda: passed.Keys(files, ROOT, inputs), lambda _: stamp, lambda: now, {})


class LedgerTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = checkout()
        first = ledger(self.files)
        self.assertEqual([TEST], first.unpassed([TEST]))
        first.record([TEST])

    def test_it_is_skipped_until_something_it_can_depend_on_changes(self) -> None:
        self.assertEqual([], ledger(self.files).unpassed([TEST]))
        self.files.write_text("app/Main.scala", "object Other\n")
        self.assertEqual([], ledger(self.files).unpassed([TEST]), "a file it never reads")
        for path in (TEST, "scripts/tool.sh", "scripts/helper.sh", "scripts/run-script-tests", "data/rows.tsv",
                     "conf.json"):
            with self.subTest(path):
                files = checkout()
                files.disk = self.files.disk
                files.write_text(path, TREE[path] + "# changed\n")
                self.assertEqual([TEST], ledger(files).unpassed([TEST]))
                files.write_text(path, TREE[path])

    def test_another_toolchain_runs_it(self) -> None:
        self.assertEqual([TEST], ledger(self.files, "python 4").unpassed([TEST]))

    def test_a_pass_of_inputs_edited_during_the_run_is_not_recorded(self) -> None:
        self.files.write_text("scripts/tool.sh", "echo two\n")
        run = ledger(self.files)
        run.unpassed([TEST])
        self.files.write_text("scripts/tool.sh", "echo three\n")
        run.record([TEST])
        self.assertEqual([TEST], ledger(self.files).unpassed([TEST]))
        self.files.write_text("scripts/tool.sh", "echo two\n")
        self.assertEqual([TEST], ledger(self.files).unpassed([TEST]))

    def test_an_old_record_is_pruned(self) -> None:
        written = self.files.mtime("/store/" + self.files.list("/store")[0])
        ledger(self.files, now=written + passed.KEPT_SECONDS + 1).record([])
        self.assertEqual([], self.files.list("/store"))


class ToolchainTest(unittest.TestCase):
    def test_it_names_each_version_and_a_missing_tool(self) -> None:
        def capture(argv: "object") -> "tuple[int, str]":
            if list(argv)[0] == "jq":  # pyright: ignore[reportArgumentType]
                raise FileNotFoundError
            return 0, "v1\n"
        said = passed.toolchain(capture)
        self.assertIn("shellcheck --version: v1", said)
        self.assertIn("jq --version: absent", said)


if __name__ == "__main__":
    unittest.main()
