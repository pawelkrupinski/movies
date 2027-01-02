#!/usr/bin/env python3
"""data_tables.py's tests: a declared table the measure read as data passes; one holding logic, or that the measure did not
find, fails naming the line; a row's date, why, kind and shape are linted; a table added needs the `Length:` trailer in its
own commit (a table dropped none). DATA_TABLES_UNDER_TEST names another copy of the tool (the mutation test's mutants)."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

TOOL = os.environ.get("DATA_TABLES_UNDER_TEST") or os.path.join(HERE, "data_tables.py")
DATA_TABLES = "quality/baselines/quality-data-tables.tsv"


def rows(*extra: str) -> str:
    return "\n".join(["# the measure's rows", "limit\tcognitive\t15", *extra]) + "\n"


class DataTablesTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.base = self.commit({DATA_TABLES: "# no tables\n"}, "base")

    def check(self, current, rng=None):
        path = os.path.join(self.dir.name, "current.tsv")
        with open(path, "w") as f:
            f.write(current)
        done = self.run_python(TOOL, "check", "--current", path, *(["--range", rng] if rng else []))
        return done.returncode, done.stdout + done.stderr

    def assert_fails(self, current, *said, rng=None):
        rc, out = self.check(current, rng)
        self.assertEqual(1, rc, out)
        for s in said:
            self.assertIn(s, out)

    def assert_passes(self, current, rng=None):
        rc, out = self.check(current, rng)
        self.assertEqual(0, rc, out)
        return out

    TABLE = "a/src/main/scala/T.scala:T.rows"
    WHY = "per-host policies: each scraped host's pace and timeouts, read by the fetcher at every request"

    def declare(self, *rows_, message="declare a table\n\nLength: the hand-written host table"):
        text = "# the data tables\n" + "".join(f"table\t{key}\t{added}\t{why}\n" for key, added, why in rows_)
        return self.commit({DATA_TABLES: text}, message)

    def test_a_declared_table_read_as_data_passes(self):
        self.declare((self.TABLE, "2026-11-22", self.WHY))
        out = self.assert_passes(rows(f"data-table\t{self.TABLE}\t300"))
        self.assertIn("data tables: 1 declared, every one read as data", out)

    def test_a_declared_table_holding_logic_fails(self):
        self.declare((self.TABLE, "2026-11-22", self.WHY))
        self.assert_fails(rows(f"not-data-table\t{self.TABLE}\t42"), "THE DATA TABLES",
                          f"{self.TABLE}: line 42 holds a def, branch, lambda or block")

    def test_a_declared_table_the_measure_did_not_find_fails(self):
        self.declare((self.TABLE, "2026-11-22", self.WHY))
        self.assert_fails(rows(f"not-data-table\t{self.TABLE}\t0"), f"{self.TABLE}: no member val of an object")
        self.assert_fails(rows(), f"{self.TABLE}: no member val of an object")

    def test_a_table_row_without_a_date_or_a_specific_why_fails(self):
        self.declare((self.TABLE, "today", self.WHY))
        self.assert_fails(rows(f"data-table\t{self.TABLE}\t300"), "is no YYYY-MM-DD date")
        self.declare((self.TABLE, "2026-11-22", "T.rows: is needed"))
        self.assert_fails(rows(f"data-table\t{self.TABLE}\t300"), "too short", "`needed` is generic")
        self.declare((self.TABLE, "2026-11-22", "a big table of rows the fetcher reads at every request it makes"))
        self.assert_fails(rows(f"data-table\t{self.TABLE}\t300"), "lead with what the table holds")

    def test_a_malformed_table_row_fails(self):
        self.commit({DATA_TABLES: f"tabel\t{self.TABLE}\t2026-11-22\t{self.WHY}\n"}, "a typo")
        self.assert_fails(rows(), f"tabel {self.TABLE}: not a table row")

    def test_a_table_row_of_the_wrong_shape_or_declared_twice_fails(self):
        self.commit({DATA_TABLES: f"table\t{self.TABLE}\t2026-11-22\n"}, "no why column")
        self.assert_fails(rows(), "not `table<TAB><path>:<Owner.member><TAB>added<TAB>why`")
        self.commit({DATA_TABLES: f"table\tT.rows\t2026-11-22\t{self.WHY}\n"}, "no path")
        self.assert_fails(rows(), "not `table<TAB><path>:<Owner.member><TAB>added<TAB>why`")
        row = f"table\t{self.TABLE}\t2026-11-22\t{self.WHY}\n"
        self.commit({DATA_TABLES: row + row}, "twice")
        self.assert_fails(rows(f"data-table\t{self.TABLE}\t300"), f"{self.TABLE} declared twice")

    def test_a_table_added_needs_the_length_trailer(self):
        head = self.declare((self.TABLE, "2026-11-22", self.WHY), message="declare a table\n\nComplexity: not this one")
        self.assert_fails(rows(f"data-table\t{self.TABLE}\t300"), "no `Length:` trailer", rng=f"{self.base}..{head}")
        start = self.declare()
        head = self.declare((self.TABLE, "2026-11-22", self.WHY))
        self.assert_passes(rows(f"data-table\t{self.TABLE}\t300"), rng=f"{start}..{head}")

    def test_a_table_dropped_needs_no_trailer(self):
        start = self.declare((self.TABLE, "2026-11-22", self.WHY))
        head = self.declare(message="the table split into a source of its own")
        self.assert_passes(rows(), rng=f"{start}..{head}")


    def test_a_malformed_measure_is_an_error_not_a_pass(self):
        rc, out = self.check("data-table\tx\n")
        self.assertEqual(2, rc, out)

class QualityTableKindsTest(unittest.TestCase):
    def test_the_quality_table_holds_every_kind_the_registry_gives_it(self):
        with open(os.path.join(HERE, "..", "..", "ratchets.tsv")) as f:
            [row] = [line for line in f if line.startswith("table\ttest/resources/quality-exceptions.tsv\t")]
        registry = row.split("trailers=")[1].split(";")[0]
        given = {kind for trailer in registry.split("|") for kind in trailer.split(":")[1].split(",")}
        sys.path.insert(0, HERE)
        import data_tables
        self.assertEqual(set(), given - set(data_tables.QUALITY_TABLE.kinds))


if __name__ == "__main__":
    unittest.main()
