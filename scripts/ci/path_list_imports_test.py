#!/usr/bin/env python3
"""Tests for scripts/ci/path_list_imports.py over in-memory trees, and the repository's own lists. Run:
python3 scripts/ci/path_list_imports_test.py"""
# script-test-reads: scripts/*.py .github/harness-aa-paths.txt .github/identity-drift-paths.txt .github/workflows/main.yml
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(REPO, "scripts", "lib"))
import path_list_imports as pli  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

TXT = ".github/some-paths.txt"
YML = ".github/workflows/w.yml"


def tree(files: dict[str, str]) -> Files:
    memory = Files.in_memory()
    for path, text in files.items():
        memory.write_text(path, text)
    return memory


def block(text: str) -> list[str]:
    lines = text.splitlines()
    begin, end, _ = pli.block_span(lines)
    return [l.strip() for l in lines[begin + 1:end]]


class Generate(unittest.TestCase):
    TOOLS = {
        "scripts/ci/check.py": "import check_values\nfrom harness import shared\n",
        "scripts/ci/check_values.py": '"""Prose naming scripts/ci/prose.py."""\nimport deeper\n',
        "scripts/ci/deeper.py": "",
        "scripts/ci/prose.py": "",
        "scripts/lib/harness/shared.py": "",
        "scripts/ci/check_test.py": "import only_the_test\n",
        "scripts/ci/only_the_test.py": "",
    }

    def test_a_module_a_listed_tool_imports_is_listed_transitively_and_what_a_hand_entry_covers_is_not(self):
        """2026-12-12: main.yml's old-ref gate named identity-slice's modules by hand and missed 34 it imports
        (identity_trees, identity_older_refs...): a change to one ran no old-ref compile."""
        files = tree({**self.TOOLS, TXT: "# a check's paths\nscripts/ci/check.py\nscripts/lib/harness/**\n"})
        text, want = pli.wanted(files, TXT)
        self.assertEqual(block(want), ["scripts/ci/check_values.py", "scripts/ci/deeper.py"])
        self.assertTrue(want.startswith(text), "the hand-written part is kept as it was")

    def test_a_test_a_directory_entry_or_an_excluded_file_is_no_root(self):
        files = tree({**self.TOOLS, TXT: "scripts/ci/check_*.py\n!scripts/ci/check_values.py\nscripts/lib/**\n"})
        self.assertEqual(block(pli.wanted(files, TXT)[1]), [], "only check_test.py and the excluded file match")

    def test_a_star_family_is_expanded_and_its_members_imports_followed(self):
        files = tree({**self.TOOLS, TXT: "scripts/ci/che*.py\n!scripts/ci/*_test.py\n"})
        self.assertEqual(block(pli.wanted(files, TXT)[1]), ["scripts/ci/deeper.py", "scripts/lib/harness/shared.py"])

    def test_the_block_inside_a_workflow_keeps_its_indentation_and_reads_only_its_own_scalar(self):
        workflow = ("jobs:\n  a:\n    steps:\n      - uses: ./x\n        with:\n          patterns: |\n"
                    "              scripts/ci/check.py\n"
                    f"              {pli.BEGIN}\n              {pli.END}\n"
                    "              !scripts/ci/deeper.py\n"
                    "      - run: scripts/ci/prose.py\n")
        files = tree({**self.TOOLS, YML: workflow})
        want = pli.wanted(files, YML)[1]
        self.assertIn(f"              {pli.BEGIN}\n              scripts/ci/check_values.py\n"
                      f"              scripts/lib/harness/shared.py\n              {pli.END}\n", want,
                      "an excluded module (deeper.py) is the list's own word, and stays out")
        self.assertEqual(pli.wanted(tree({**self.TOOLS, YML: want}), YML)[1], want, "written once, it is current")

    def test_a_current_block_is_kept_and_a_stale_one_rewritten(self):
        files = tree({**self.TOOLS, TXT: "scripts/ci/check.py\n"})
        want = pli.wanted(files, TXT)[1]
        files.write_text(TXT, want)
        self.assertEqual(pli.wanted(files, TXT), (want, want))
        files.write_text("scripts/ci/deeper.py", "import prose\n")
        self.assertIn("scripts/ci/prose.py", block(pli.wanted(files, TXT)[1]), "a new import is listed")


class Repository(unittest.TestCase):
    def test_every_list_s_block_is_current(self):
        files = Files(LocalDisk(), REPO)
        for path in pli.LISTS:
            with self.subTest(path):
                text, want = pli.wanted(files, path)
                self.assertEqual(text, want, f"run: python3 scripts/ci/path_list_imports.py --write {path}")


if __name__ == "__main__":
    unittest.main()
