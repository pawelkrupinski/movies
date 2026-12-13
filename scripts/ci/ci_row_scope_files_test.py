#!/usr/bin/env python3
"""ci_row_scope's reads over an in-memory checkout (tool_files' Files): which scripts a row can run, the files it
walks (pruning node_modules and target, never following a linked directory) and the verdict of a push's paths."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from functools import partial

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
sys.path.insert(0, HERE)
import ci_row_scope  # noqa: E402
from seams.tool_files import Files, InMemoryDisk  # noqa: E402


def checkout() -> Files:
    files = Files.in_memory("/repo")
    files.write_text(".github/workflows/ci.yml", "run: scripts/ci/tree-unchanged.sh\n")
    files.write_text("scripts/ci/tree-unchanged.sh", '#!/bin/sh\n. "$here/../tool-conventions.sh"\n# see scripts/identity-measure\n')
    files.write_text("scripts/tool-conventions.sh", "# c\n")
    files.write_text("scripts/identity-measure", "# m\n")
    return files


class FilesUnderTest(unittest.TestCase):
    def test_a_file_is_itself_a_missing_path_is_none_and_a_tree_skips_what_is_pruned_in_walk_order(self) -> None:
        files = Files.in_memory("/repo")
        for path in ("e2e/src/b.scala", "e2e/src/a.scala", "e2e/src/z/c.scala", "e2e/src/node_modules/x.js", "e2e/src/target/y.class"):
            files.write_text(path, "x")
        self.assertEqual(["e2e/src/a.scala"], ci_row_scope.files_under(files, "e2e/src/a.scala"))
        self.assertEqual([], ci_row_scope.files_under(files, "nothing"))
        self.assertEqual(["e2e/src/a.scala", "e2e/src/b.scala", "e2e/src/z/c.scala"], ci_row_scope.files_under(files, "e2e/src"))

    def test_a_linked_directory_is_not_followed(self) -> None:
        files = Files.in_memory("/repo")
        files.write_text("d/real/a.txt", "x")
        assert isinstance(files.disk, InMemoryDisk)
        files.disk.make_directories("/repo/d/link")
        files.disk.links.add("/repo/d/link")
        self.assertEqual(["d/real/a.txt"], ci_row_scope.files_under(files, "d"))

    def test_text_of_is_empty_for_a_binary_or_a_missing_file(self) -> None:
        files = Files.in_memory("/repo")
        files.write_bytes("bin", b"a\0b")
        files.write_text("txt", "hello")
        self.assertEqual(("", "", "hello"), (ci_row_scope.text_of(files, "bin"), ci_row_scope.text_of(files, "none"),
                                              ci_row_scope.text_of(files, "txt")))


class MovesTest(unittest.TestCase):
    def test_a_script_a_consumer_names_or_a_live_one_sources_moves_the_rows_and_another_does_not(self) -> None:
        files = checkout()
        files.write_text("scripts/unrelated.sh", "# u\n")
        self.assertTrue(ci_row_scope.moves(files, "pages", ["scripts/ci/tree-unchanged.sh"], "."))
        self.assertTrue(ci_row_scope.moves(files, "pages", ["scripts/tool-conventions.sh"], "."))
        self.assertFalse(ci_row_scope.moves(files, "pages", ["scripts/unrelated.sh", "docs/a.md", ""], "."))
        self.assertTrue(ci_row_scope.moves(files, "pages", ["web/app.scala"], "."))


class OutputsTest(unittest.TestCase):
    def test_every_row_runs_and_the_step_output_is_appended_in_memory(self) -> None:
        files = Files.in_memory("/repo")
        files.write_text("out", "earlier=1\n")
        outputs = ci_row_scope.Outputs(None, None, {"PULL_REQUEST": "7"}, partial(files.append_text, "out"), files)  # pyright: ignore[reportArgumentType]
        with contextlib.redirect_stdout(io.StringIO()) as said:
            self.assertEqual(0, outputs.run())
        self.assertEqual("a pull request: every row runs\n", said.getvalue())
        self.assertEqual("earlier=1\ne2e=true\npages=true\nbrowsers=true\n", files.read_text("out"))


if __name__ == "__main__":
    unittest.main()
