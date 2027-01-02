#!/usr/bin/env python3
"""THE QUALITY EXCEPTIONS' ROWS (quality_exception_rows.py): a row with a date and a specific why, added under its kind's
trailer, passes; a generic why, a missing date, a row of a kind the table does not hold, or a row added without its kind's
trailer (another kind's does not count) is refused. The limits are the quality ratchets' to hold (quality_ratchet_test.py,
the library's py_quality tests, and the library's test_js_gate_verdicts.py)."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import tempfile
import unittest
from typing import Generator, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
from harness import cli_harness  # noqa: E402
import quality_exception_rows as rows  # noqa: E402

SPECIFIC = ("cognitive\ta/src/main/scala/P.scala:P.parse\t2026-12-16\tURL grammar: the one parser of the filter pill's query"
            " grammar, one state per token\t14\n")


@contextlib.contextmanager
def committed(table: str, message: str) -> Generator[str]:
    """A scratch checkout whose second commit adds `table` with `message`."""
    old = os.getcwd()
    with tempfile.TemporaryDirectory() as root:
        os.chdir(root)
        try:
            cli_harness.scratch_repo(root)
            os.makedirs("test/resources")
            with open("README", "w") as f:
                f.write("base\n")
            cli_harness.commit_all(root, "base")
            with open(rows.TABLE.path, "w") as f:
                f.write(table)
            cli_harness.commit_all(root, message)
            yield root
        finally:
            os.chdir(old)


def run(range_: str) -> Tuple[int, str]:
    out = io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
        code = rows.main(["check", "--range", range_])
    return code, out.getvalue()


class QualityExceptionRowsTest(unittest.TestCase):
    def test_a_specific_dated_row_under_its_kinds_trailer_passes(self) -> None:
        with committed(SPECIFIC, "keep the parser\n\nComplexity: the grammar's one state machine\nCo-Authored-By: x <x@x>"):
            code, said = run("HEAD~1..HEAD")
        self.assertEqual(0, code, said)

    def test_a_row_added_without_its_kinds_trailer_is_refused_another_kinds_does_not_count(self) -> None:
        for message in ("keep the parser\n\nCo-Authored-By: x <x@x>", "keep the parser\n\nLength: not this kind's\nCo-Authored-By: x <x@x>"):
            with self.subTest(message=message), committed(SPECIFIC, message):
                code, said = run("HEAD~1..HEAD")
            self.assertEqual(1, code, said)
            self.assertIn("no `Complexity:` trailer", said)

    def test_a_source_rules_row_is_kept_under_design(self) -> None:
        row = ("loop-query\ta/src/server.ts\t2027-01-02\tprocess start-up: builds each local asset once in turn, no query to"
               " batch behind the loop\t2\n")
        with committed(row, "keep the start-up loop\n\nDesign: nothing to batch\nCo-Authored-By: x <x@x>"):
            code, said = run("HEAD~1..HEAD")
        self.assertEqual(0, code, said)

    def test_a_generic_why_a_missing_date_or_an_unknown_kind_is_refused(self) -> None:
        for row, expected in (("cognitive\tscripts/x.py:f\t2026-12-16\tneeded for now\t14\n", "is generic"),
                              (SPECIFIC.replace("2026-12-16", "today"), "no YYYY-MM-DD date"),
                              (SPECIFIC.replace("cognitive", "mixed", 1), "not a ")):
            with self.subTest(expected=expected), committed(row, "keep\n\nComplexity: kept\nCo-Authored-By: x <x@x>"):
                code, said = run("HEAD~1..HEAD")
            self.assertEqual(1, code, said)
            self.assertIn(expected, said)


if __name__ == "__main__":
    unittest.main()
