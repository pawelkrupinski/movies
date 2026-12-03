#!/usr/bin/env python3
"""THE ONE EXCEPTION MODEL's tests (exemptions.py `Table` / `refusals`): a key at its row's limit passes; one past it
(a rise) or below it (an unrecorded fall) is refused; a row whose key is within its rule again is stale; a table that
lists every measured key refuses one with no row; a presence-only table (no limit) admits its key whole and strikes a
stale row; a row's date, why (per table) and kind are linted; a row added or loosened needs its kind's trailer, a limit
lowered (the fall recorded) none."""
from __future__ import annotations

import contextlib
import os
import sys
import tempfile
import unittest
from typing import Generator

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), place) for place in ("lib", "ci")] + [HERE]
from harness import cli_harness  # noqa: E402
import exemptions  # noqa: E402

WHY = "test-world builder: makes each scenario's temp root and removes it whole, which tool_files cannot do"
LIMITED = exemptions.Table("t/exceptions.tsv", trailers={"Design": ("effect", "mixed")})
LISTING = exemptions.Table("t/exceptions.tsv", trailers={"Design": ("sleep-use",)}, unlisted="use(s) with no row")
PRESENCE = exemptions.Table("t/keeps.tsv", only_kinds=("keep",), limited=False)


def row(kind: str, key: str, limit: str = "", why: str = WHY, added: str = "2026-12-02") -> str:
    return f"{kind}\t{key}\t{added}\t{why}" + (f"\t{limit}" if limit else "") + "\n"


@contextlib.contextmanager
def repo() -> Generator[str]:
    """A scratch git checkout whose base commit holds an empty table; the working directory while it lives."""
    old = os.getcwd()
    with tempfile.TemporaryDirectory() as root:
        os.chdir(root)
        try:
            cli_harness.scratch_repo(root)
            os.makedirs("t")
            with open(LIMITED.path, "w") as f:
                f.write("# the table\n")
            cli_harness.commit_all(root, "base")
            yield root
        finally:
            os.chdir(old)


def commit_table(root: str, text: str, trailer: str = "") -> None:
    with open(LIMITED.path, "w") as f:
        f.write(text)
    cli_harness.commit_all(root, "table\n\nwhy\n\n" + (trailer + "\n" if trailer else "") + "Co-Authored-By: x <x@x>")


class LimitedTableTest(unittest.TestCase):
    def test_a_key_at_its_limit_passes(self) -> None:
        self.assertEqual([], exemptions.refusals(LIMITED, row("effect", "a.py:files", "2"), {("effect", "a.py:files"): 2.0}))

    def test_a_rise_past_the_limit_is_refused(self) -> None:
        found = exemptions.refusals(LIMITED, row("effect", "a.py:files", "2"), {("effect", "a.py:files"): 3.0})
        self.assertEqual(["effect a.py:files: 3, past its exemption's limit 2 -- cut it back, or raise the limit with the"
                          " kind's trailer"], found)

    def test_an_unrecorded_fall_is_refused(self) -> None:
        found = exemptions.refusals(LIMITED, row("effect", "a.py:files", "2"), {("effect", "a.py:files"): 1.0})
        self.assertIn("fell to 1, below its exemption's limit 2", found[0])

    def test_a_key_within_its_rule_again_strikes_its_row(self) -> None:
        found = exemptions.refusals(LIMITED, row("effect", "a.py:files", "2"), {})
        self.assertEqual(["effect a.py:files: within its rule now (or gone): strike its exemption"], found)

    def test_only_judged_keys_are_held(self) -> None:
        self.assertEqual([], exemptions.refusals(LIMITED, row("effect", "a.py:files", "2"), {}, judged=lambda k: False))

    def test_a_row_with_no_limit_is_refused(self) -> None:
        found = exemptions.refusals(LIMITED, row("effect", "a.py:files"), {("effect", "a.py:files"): 2.0})
        self.assertEqual(["effect a.py:files: no `limit` column (the value it measured when exempted: 2)"], found)

    def test_a_measured_key_with_no_row_passes_unless_the_table_lists_every_one(self) -> None:
        measured = {("sleep-use", "S.scala"): 1.0}
        self.assertEqual([], exemptions.refusals(LIMITED, "", measured))
        self.assertEqual(["sleep-use S.scala: 1 use(s) with no row"], exemptions.refusals(LISTING, "", measured))

    def test_a_row_of_a_kind_the_table_does_not_hold_is_refused(self) -> None:
        found = exemptions.refusals(LISTING, row("effect", "a.py", "1"), {})
        self.assertEqual(["effect a.py: not a sleep-use row"], found)

    def test_a_rows_date_and_specific_why_are_linted(self) -> None:
        found = exemptions.refusals(LIMITED, row("effect", "a.py", "1", why="it is needed", added="lately"),
                                    {("effect", "a.py"): 1.0})
        self.assertIn("effect a.py: its `added` column 'lately' is no YYYY-MM-DD date", found)
        self.assertTrue(any("`needed` is generic" in p for p in found), found)


class PresenceTableTest(unittest.TestCase):
    def test_a_keep_admits_its_key_whole_and_a_stale_one_is_struck(self) -> None:
        keeps = row("keep", "scripts/big", why="hook entry point: git runs it before any Python venv exists, so it stays shell")
        self.assertEqual([], exemptions.refusals(PRESENCE, keeps, {("keep", "scripts/big"): 7.0}))
        self.assertEqual(["keep scripts/big: within its rule now (or gone): strike its row"],
                         exemptions.refusals(PRESENCE, keeps, {}))

    def test_its_reason_lint_is_the_tables_own(self) -> None:
        seen = {("keep", "scripts/big"): 1.0}
        generic = exemptions.refusals(PRESENCE, row("keep", "scripts/big", why="hook entry point: too complex to move, kept for now"), seen)
        self.assertTrue(any("`complex` is generic" in p for p in generic), generic)
        self.assertTrue(any("lead with the class's role" in p for p in exemptions.refusals(PRESENCE, row("keep", "scripts/big", why="w" * 60), seen)))
        self.assertEqual([], exemptions.refusals(PRESENCE, row("keep", "scripts/big", why="hook entry point: runs before any Python venv exists"), seen))


class DataTableReasonTest(unittest.TestCase):
    KEY = "a/src/main/scala/T.scala:T.rows"
    TABLE = exemptions.Table("t/tables.tsv", trailers={"Length": ("table",)}, limited=False, reason=exemptions.data_table_reason)
    GOOD = "per-host policies: each scraped host's pace and timeouts, read by the fetcher at every request"

    def lint(self, why: str) -> list[str]:
        return exemptions.refusals(self.TABLE, row("table", self.KEY, why=why), {("table", self.KEY): 1.0})

    def test_a_why_leading_with_what_the_table_holds_passes(self) -> None:
        self.assertEqual([], self.lint(self.GOOD))

    def test_a_why_with_no_lead_is_refused(self) -> None:
        self.assertEqual(1, len([p for p in self.lint("a big table of rows the fetcher reads at every request it makes") if "lead with what" in p]))

    def test_a_short_or_generic_why_is_refused(self) -> None:
        self.assertTrue(any("too short" in p for p in self.lint("T.rows: is needed")))
        self.assertTrue(any("`needed` is generic" in p for p in self.lint(self.GOOD + ", which is needed")))

    def test_the_members_name_counts_for_nothing(self) -> None:
        self.assertTrue(any("too short" in p for p in self.lint("rows: T.rows T.rows T.rows T.rows T.rows T.rows T.rows")))


class TrailerTest(unittest.TestCase):
    def refused(self, before: str, after: str, trailer: str = "") -> list[str]:
        with repo() as root:
            commit_table(root, before)
            commit_table(root, after, trailer)
            return exemptions.refusals(LIMITED, after, {("effect", "a.py:files"): 2.0, ("effect", "a.py:network"): 1.0},
                                       ["HEAD~1..HEAD"], judged=lambda k: k == "a.py:files")

    def test_a_row_added_needs_its_kinds_trailer(self) -> None:
        added = row("effect", "a.py:files", "2")
        self.assertEqual([" table: exemption effect a.py:files added (no `Design:` trailer)"],
                         [p[9:] for p in self.refused("", added)])
        self.assertEqual([], self.refused("", added, "Design: the builder removes its temp root whole"))

    def test_a_row_loosened_needs_it_and_a_limit_lowered_does_not(self) -> None:
        self.assertEqual([" table: exemption effect a.py:files loosened (no `Design:` trailer)"],
                         [p[9:] for p in self.refused(row("effect", "a.py:files", "1"), row("effect", "a.py:files", "2"))])
        self.assertEqual([], self.refused(row("effect", "a.py:files", "3"), row("effect", "a.py:files", "2")))


if __name__ == "__main__":
    unittest.main()
