#!/usr/bin/env python3
"""weekly_exceptions.py: the week's report lists, in one list over the registry of exception tables (exception_tables.py),
each commit that adds (or loosens) a row of any exception table and each commit carrying `Design:` in its final trailer
block, with the trailer values that admit it, the rows it added and whether a row has been struck since."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
ROOT = os.path.dirname(os.path.dirname(HERE))
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402
import exception_tables  # noqa: E402

TOOL = os.path.join(HERE, "weekly_exceptions.py")
CO = "Co-Authored-By: A <a@b.c>"
BASELINE = "test/resources/design-baseline.tsv"
RULES = "test/resources/design-rules.tsv"
COUPLING = "test/resources/coupling-exemptions.tsv"
SLEEPS = "test/resources/sleep-exceptions.tsv"
KEEPS = "test/resources/shell-keeps.tsv"
REASON = "the lock seam is the port locks' one kernel adapter"
STAGE_WHY = "pipeline stage: clusters a family's members; needs the evidence, edges and solver it sequences"
SLEEP_WHY = "sleep adapter: the one blocking sleep the roots hand down to every injected parameter"
CLASS_ROW = f"class\tservices.identity.Clustering\t2026-11-19\t{STAGE_WHY}\texempt\n"
ROOT_ROW = "root\tmodules.*\t2026-11-18\tcomposition root: every collaboration is wired here, so its fan-out is the size\texempt\n"


class RegistryTest(unittest.TestCase):
    def test_every_table_has_its_own_file_and_kinds(self) -> None:
        paths = [t.path for t in exception_tables.TABLES]
        self.assertEqual(len(paths), len(set(paths)))
        self.assertEqual(7, len(paths))
        for t in exception_tables.TABLES:
            self.assertTrue(os.path.isfile(os.path.join(ROOT, t.path)), t.path)
            self.assertTrue(t.kinds, t.path)

    def test_the_escape_trailers_admit_a_table_and_the_watched_files_exist(self) -> None:
        admitted = {name for t in exception_tables.TABLES for name in t.trailers} | set(exception_tables.WATCHED)
        for name in exception_tables.ESCAPE_TRAILERS:
            self.assertIn(name, admitted)
        for paths in exception_tables.WATCHED.values():
            for path in paths:
                self.assertTrue(os.path.isfile(os.path.join(ROOT, path)), path)


class WeeklyExceptionsTest(ScratchRepositoryCase):
    def setUp(self) -> None:
        super().setUp()
        self.commit({BASELINE: "# rows\neffect\ta.py\t1\n", RULES: "adapter\tpy\tx.py\tfiles\n", COUPLING: ROOT_ROW}, "base")

    def report(self) -> str:
        done = self.run_python(TOOL, "--since", "7d")
        self.assertEqual(0, done.returncode, done.stderr)
        return done.stdout

    def entry(self, subject: str) -> str:
        """The report's entry for the commit with `subject`, or ""."""
        return next((e.rstrip("\n") + "\n" for e in self.report().split("\n- ") if e.split("\n")[0].endswith(subject)), "")

    def test_a_design_trailer_is_listed_with_its_reason_and_the_rows_it_added(self) -> None:
        sha = self.commit({BASELINE: "# rows\neffect\ta.py\t1\n# new\nmixed\tb.py:f\t3\n",
                           RULES: "adapter\tpy\tx.py\tfiles\nadapter\tpy\ty.py\tfiles\n"},
                          f"tools: the lock seam\n\nDesign: {REASON}\n{CO}")
        out = self.report()
        self.assertIn(f" {sha[:9]} tools: the lock seam\n", out)
        self.assertIn(f"  Design: {REASON}\n", out)
        self.assertIn("  + design-baseline.tsv: mixed\tb.py:f\t3\n", out)
        self.assertIn("  + design-rules.tsv: adapter\tpy\ty.py\tfiles\n", out)
        self.assertNotIn("# new", out)
        self.assertNotIn("a.py", out)

    def test_a_new_exception_row_is_listed_with_its_trailer_and_struck_once_gone(self) -> None:
        sha = self.commit({COUPLING: ROOT_ROW + CLASS_ROW}, f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}\n{CO}")
        out = self.report()
        self.assertIn(f" {sha[:9]} Clustering exempt\n", out)
        self.assertIn(f"  Coupling: exempt Clustering — {STAGE_WHY}\n", out)
        self.assertIn(f"  + coupling-exemptions.tsv: {CLASS_ROW.rstrip()}\n", out)
        self.assertNotIn("row(s) struck since)", out)
        self.commit({COUPLING: ROOT_ROW}, f"Clustering cut\n\n{CO}")
        out = self.report()
        self.assertNotIn(f"  + coupling-exemptions.tsv: {CLASS_ROW.rstrip()}", out)
        self.assertIn("  (1 of its 1 row(s) struck since)\n", out)

    def test_a_raised_limit_is_listed_and_a_lowered_one_is_not(self) -> None:
        sleep = f"sleep-use\ta/S.scala\t2026-12-02\t{SLEEP_WHY}\t"
        self.commit({SLEEPS: sleep + "2\n"}, "a sleep")
        self.commit({SLEEPS: sleep + "1\n"}, "fell")
        self.assertEqual("", self.entry("fell"))
        self.commit({SLEEPS: sleep + "3\n"}, f"raised\n\nDesign: {REASON}\n{CO}")
        self.assertIn(f"  + sleep-exceptions.tsv: {sleep}3\n", self.entry("raised"))

    def test_every_registered_table_is_read(self) -> None:
        keep = "keep\tscripts/x.sh\t2026-12-02\truns before any Python venv exists in a fresh clone of the repository\n"
        self.commit({KEEPS: keep}, "a keep")
        self.assertIn(f"  + shell-keeps.tsv: {keep.rstrip()}\n", self.entry("a keep"))

    def test_a_trailer_without_rows_is_listed_as_such(self) -> None:
        self.commit({"x.txt": "x\n"}, f"tools: an effect moved\n\nDesign: {REASON}\n{CO}")
        out = self.entry("tools: an effect moved")
        self.assertIn(f"  Design: {REASON}\n", out)
        self.assertNotIn("  + ", out)

    def test_a_design_line_outside_the_final_block_and_a_commit_without_a_row_are_not_listed(self) -> None:
        self.commit({"x.txt": "x\n"}, f"tools: prose\n\nDesign: {REASON}\n\nsome more words\n\n{CO}")
        self.commit({BASELINE: "effect\tc.py\t1\n"}, f"tools: no trailer\n\n{CO}")
        out = self.report()
        self.assertNotIn("tools: prose", out)
        self.assertNotIn("tools: no trailer", out)
        self.assertNotIn("c.py", out)


class AdapterAndStandingTest(ScratchRepositoryCase):
    ADAPTER = "adapter\tscala\tweb/src/main/scala/ShareCardStore.scala\tfiles"
    KEEP = ("keep\tworker/a/B.scala:B.run\t2026-12-03\t"
            "thin dispatch: it only dispatches on the store's answer, whose read heads the branch")
    MIXED_KEEPS = "test/resources/scala-mixed-keeps.tsv"

    def setUp(self) -> None:
        super().setUp()
        self.commit({RULES: "adapter\tpy\tx.py\tfiles\n"}, "base")

    def test_a_new_adapter_row_is_listed_with_its_commit_message_reason_and_no_trailer(self) -> None:
        sha = self.commit({RULES: f"adapter\tpy\tx.py\tfiles\n{self.ADAPTER}\n"},
                          f"declare ShareCardStore an adapter\n\nIt reads its card files itself, so the rows cleared.\n\n{CO}")
        out = self.run_python(TOOL, "--since", "7d").stdout
        self.assertIn(f" {sha[:9]} declare ShareCardStore an adapter\n", out)
        self.assertIn("  adapter reason (commit message): It reads its card files itself, so the rows cleared.\n", out)
        self.assertEqual(1, out.count(f"  + design-rules.tsv: {self.ADAPTER}\n"))

    def test_a_non_adapter_row_of_the_design_rules_is_not_listed(self) -> None:
        self.commit({RULES: "adapter\tpy\tx.py\tfiles\nlimit\tfoo\t3\n"}, f"a limit\n\n{CO}")
        self.assertNotIn("a limit", self.run_python(TOOL, "--since", "7d").stdout)

    def test_the_standing_listing_shows_every_kept_row_with_its_reason(self) -> None:
        self.commit({self.MIXED_KEEPS: f"# keeps\n{self.KEEP}\n"}, f"keep one\n\nDesign: thin\n{CO}")
        out = self.run_python(TOOL, "--standing").stdout
        self.assertIn("## Mixed rows kept as thin dispatch (scala-mixed-keeps.tsv): 1", out)
        self.assertIn("- worker/a/B.scala:B.run (added 2026-12-03): thin dispatch: it only dispatches", out)


class QuietWeekTest(ScratchRepositoryCase):
    def test_a_week_with_nothing_says_so(self) -> None:
        self.commit({"x.txt": "x\n"}, "tools: nothing excepted")
        self.assertIn("No exception rows added and no `Design:` trailers.", self.run_python(TOOL, "--since", "7d").stdout)


class ReviewableListingTest(ScratchRepositoryCase):
    """The owner's 2026-12-07 ask: a count summary on top, the newest commit first, each trailer kind listed with the rows it
    raised, a baseline it created as one line, a fall no row, and every row marked once struck."""
    COMPLEXITY = "test/resources/complexity-baseline.tsv"

    def setUp(self) -> None:
        super().setUp()
        self.commit({self.COMPLEXITY: "limit\tcognitive\t10\ncognitive\ta/A.scala:A.run\t20\ncognitive\ta/A.scala:A.fall\t30\n"}, "base")

    def report(self) -> str:
        return self.run_python(TOOL, "--since", "7d").stdout

    def test_a_complexity_trailer_lists_the_rows_it_raised_and_not_the_falls(self) -> None:
        self.commit({self.COMPLEXITY: "limit\tcognitive\t10\ncognitive\ta/A.scala:A.run\t25\ncognitive\ta/A.scala:A.fall\t12\n"},
                    f"a raise\n\nComplexity: the parser needs the branch\n{CO}")
        out = self.report()
        self.assertIn("  Complexity: the parser needs the branch\n", out)
        self.assertIn("  + complexity-baseline.tsv: cognitive\ta/A.scala:A.run\t25\n", out)
        self.assertNotIn("A.fall", out)

    def test_the_newest_commit_comes_first_under_a_count_summary(self) -> None:
        self.commit({"x.txt": "1\n"}, f"first\n\nLength: why one\n{CO}")
        self.commit({"x.txt": "2\n"}, f"second\n\nTyping: why two\n{CO}")
        out = self.report()
        self.assertLess(out.index("Summary: 2 commit(s) listed; 0 row(s) added"), out.index(" second\n"))
        self.assertLess(out.index(" second\n"), out.index(" first\n"))
        self.assertIn("commits per trailer: Length 1, Typing 1.", out)

    def test_a_created_baseline_is_one_line_and_a_row_struck_since_is_counted_not_listed(self) -> None:
        self.commit({"test/resources/length-baseline.tsv": "limit\tmethod-lines\t50\nmethod-lines\ta/B.scala:B.m\t60\n"},
                    f"new baseline\n\nLength: first freeze\n{CO}")
        self.commit({self.COMPLEXITY: "limit\tcognitive\t10\ncognitive\ta/A.scala:A.fall\t30\ncognitive\ta/C.scala:C.m\t18\n"},
                    f"a new row\n\nComplexity: needs it\n{CO}")
        self.commit({self.COMPLEXITY: "limit\tcognitive\t10\ncognitive\ta/A.scala:A.fall\t30\n"}, f"cut it\n\n{CO}")
        out = self.report()
        self.assertIn("  + length-baseline.tsv: created with 2 rows\n", out)
        self.assertNotIn("C.scala:C.m", out)
        self.assertIn("  (1 of its 1 row(s) struck since)\n", out)
        self.assertIn("2 row(s) added, 1 still standing, 1 struck since", out)

    def test_a_long_row_list_is_cut_to_a_count(self) -> None:
        rows = "".join(f"cognitive\ta/F{i}.scala:F.m\t20\n" for i in range(12))
        self.commit({self.COMPLEXITY: "limit\tcognitive\t10\n" + rows}, f"many\n\nComplexity: a freeze\n{CO}")
        out = self.report()
        self.assertIn("  ... and 4 more standing row(s): git show ", out)
        self.assertLess(len(out.splitlines()), 25)


if __name__ == "__main__":
    unittest.main()
