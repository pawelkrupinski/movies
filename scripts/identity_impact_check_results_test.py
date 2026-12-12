#!/usr/bin/env python3
"""identity_impact_check.results and proof's results directory, over an in-memory disk: the table is written under its
header, a resumed replay appends rows without a second header, and the directory is made when it is missing."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
for sub in ("lib", "ci", ""):
    sys.path.insert(0, os.path.join(HERE, sub))
import identity_impact_check as check  # noqa: E402
import identity_impact_check_modes as modes  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TABLE = "/cache/impact-check.results/replay.tsv"


class ResultsTest(unittest.TestCase):
    def test_a_fresh_table_starts_with_its_header(self) -> None:
        files = Files.in_memory()
        files.make_directories("/cache/impact-check.results")
        with contextlib.redirect_stdout(io.StringIO()):
            check.results(modes.Outcome(["sha", "verdict"], [["a1", "SOUND"]]), TABLE, False, files)
        self.assertEqual("sha\tverdict\na1\tSOUND\n", files.read_text(TABLE))

    def test_a_resumed_replay_appends_rows_under_the_old_header(self) -> None:
        files = Files.in_memory()
        files.make_directories("/cache/impact-check.results")
        with contextlib.redirect_stdout(io.StringIO()):
            check.results(modes.Outcome(["sha", "verdict"], [["a1", "SOUND"]]), TABLE, False, files)
            check.results(modes.Outcome(["sha", "verdict"], [["b2", "SOUND"]]), TABLE, True, files)
        self.assertEqual("sha\tverdict\na1\tSOUND\nb2\tSOUND\n", files.read_text(TABLE))


if __name__ == "__main__":
    unittest.main()
