#!/usr/bin/env python3
"""ratchet_diff.py (scripts/ratchet-diff): every ratchet row changed between two refs, read from the committed
baselines at each -- marked fell / rose / new / removed / moved (a source git renames keeps its rows, a class moved to
another package keeps its fan-out row) -- with each metric's totals and rows still over the limit; the head side from
measured rows instead (--measure's) shows a fall the baselines never recorded; --tsv gives the same rows."""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
TOOL = os.path.join(HERE, "ratchet_diff.py")
WRAPPER = os.path.join(os.path.dirname(HERE), "ratchet-diff")
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import commit_files, scratch_repo  # noqa: E402

COMPLEXITY = "test/resources/complexity-baseline.tsv"
LENGTH = "test/resources/length-baseline.tsv"
DUPLICATION = "test/resources/duplication-baseline.tsv"
COUPLING = "test/resources/coupling-baseline.tsv"
JS = "test/resources/js-quality-baseline.tsv"
JS_LIMITS = "limit\tcognitive\t10\nlimit\tcopies\t0\n"
SWIFT = "test/resources/swift-quality-baseline.tsv"
SHELL = "test/resources/shell-baseline.tsv"
DESIGN = "test/resources/design-baseline.tsv"
EXCEPTIONS = "test/resources/quality-exceptions.tsv"
COUPLING_EXEMPTIONS = "test/resources/coupling-exemptions.tsv"
CONCURRENCY = "test/resources/concurrency-exceptions.tsv"
SYNC = "test/resources/synchronized-baseline.tsv"
REGISTRY = "ratchets.tsv"
# the exception tables the diff reads are the registry's `table` rows, with the kinds each holds
REGISTRY_TEXT = ("table\t" + EXCEPTIONS + "\ttrailers=Coupling:logic-fanout\n"
                 "table\t" + COUPLING_EXEMPTIONS + "\ttrailers=Coupling:root,class,package\n"
                 "table\t" + CONCURRENCY + "\ttrailers=Design:lock-use,thread-new\n")
OLD_SRC = "web/src/main/scala/services/Old.scala"
NEW_SRC = "web/src/main/scala/services/moved/Old.scala"
UNTOUCHED_SRC = "web/src/main/scala/services/Untouched.scala"
SOURCE = "".join(f"  def line{i}(x: Int): Int = x * {i} + {i * i} // a body git can follow\n" for i in range(30))


def complexity(*rows: str) -> str:
    return "\n".join(["# the complexity baseline", "limit\tcognitive\t15", "limit\tcyclomatic\t10", "limit\tinner-defs\t2", *rows]) + "\n"


def coupling(*rows: str) -> str:
    return "\n".join(["limit\tfanout\t9", "limit\tdistance\t20", "ce\tmodels\t3", *rows]) + "\n"


BASE_FILES = {
    COMPLEXITY: complexity(f"cognitive\t{OLD_SRC}:Old.run\t30", "cognitive\tweb/src/main/scala/A.scala:A.fall\t25",
                           "cyclomatic\tweb/src/main/scala/A.scala:A.gone\t14"),
    LENGTH: "limit\tmethod-lines\t50\nlimit\tfile-lines\t800\nmethod-lines\tweb/src/main/scala/A.scala:A.fall\t60\n",
    DUPLICATION: "limit\tcopies\t0\n",
    COUPLING: coupling("ce\tservices.tasktypes\t4", "logic-fanout\tservices.kept.Big\t12", "fanout\tservices.web.Hub\t20", "fanout\tservices.exempt.Root\t14", "fanout\tservices.web.Shrunk\t15", "distance\tservices.web\t30"),
    REGISTRY: REGISTRY_TEXT,
    SYNC: "lock-use\tweb/src/main/scala/L.scala\t1\nsync-use\tweb/src/main/scala/M.scala\t1\n",
    OLD_SRC: "package services\n\nobject Old {\n" + SOURCE + "}\n",
    UNTOUCHED_SRC: "package services\n\nobject Untouched {\n  val table: Seq[Int] = Seq(1)\n}\n",
    JS: JS_LIMITS + "cognitive\tweb/src/main/assets/js/a.js:render\t15\ncopies\tweb/src/main/assets/js/a.js\t2\n",
    SWIFT: JS_LIMITS + "cognitive\tios/Kinowo/A.swift:body\t14\n",
    SHELL: "limit\tshell-lines\t150\nshell-lines\tscripts/old.sh\t200\n",
    DESIGN: "limit\tsuffix\t0\nlimit\tfanout\t9\nfanout\tscripts/a.py\t12\nsuffix\tweb/A.scala:AHandler\t1\nabbreviation\tweb/A.scala:cfg\t1\nimport-io\tscripts/x.py\t1\n",
}
HEAD_FILES = {
    COMPLEXITY: complexity(f"cognitive\t{NEW_SRC}:Old.run\t30", "cognitive\tweb/src/main/scala/A.scala:A.fall\t18",
                           "inner-defs\tweb/src/main/scala/B.scala:B.fresh\t3"),
    LENGTH: BASE_FILES[LENGTH] + f"method-lines\t{UNTOUCHED_SRC}:Untouched.table\t70\n",
    COUPLING: coupling("fanout\tservices.movies.Hub\t20", "fanout\tservices.web.Shrunk\t12", "distance\tservices.web\t31",
                       "cycle-edge\tservices.a->services.b\t2"),
    EXCEPTIONS: "# the exception table\nlogic-fanout\tservices.kept.Big\t2026-12-17\tpipeline stage: sequences the stages it needs\t12\n",
    COUPLING_EXEMPTIONS: "# the coupling exemptions\nclass\tservices.exempt.Root\t2026-12-22\tcomposition root: wires what it sequences\texempt\n",
    SYNC: "",
    CONCURRENCY: "lock-use\tweb/src/main/scala/L.scala\t2026-12-22\tcache guard: no atomic structure holds this invariant\t1\nsync-use\tweb/src/main/scala/M.scala\t2026-12-22\tnot a kind this table holds at all\t1\n",
    OLD_SRC: None,
    NEW_SRC: "package services.moved\n\nobject Old {\n" + SOURCE + "}\n",
    JS: JS_LIMITS + "cognitive\tweb/src/main/assets/js/a.js:render\t12\ncopies\tweb/src/main/assets/js/a.js\t3\n",
    SWIFT: JS_LIMITS + "cognitive\tios/Kinowo/A.swift:body\t11\n",
    SHELL: "limit\tshell-lines\t150\n",
    DESIGN: "limit\tsuffix\t0\nlimit\tfanout\t9\nfanout\tscripts/a.py\t10\n",
}


class RatchetDiffTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.repo = os.path.join(self.dir.name, "repo")
        self.env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        self.env.update(GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                        GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        scratch_repo(self.repo)
        self.base = self.commit(BASE_FILES, "base")
        self.head = self.commit(HEAD_FILES, "head")

    def tearDown(self):
        self.dir.cleanup()

    def commit(self, files, message):
        return commit_files(self.repo, files, message)

    def run_tool(self, *args):
        done = subprocess.run([sys.executable, "-I", "-B", TOOL, "--base", self.base, *args],
                              cwd=self.repo, env=self.env,
                              capture_output=True, text=True)
        self.assertEqual(0, done.returncode, done.stderr)
        return done.stdout

    def test_every_changed_row_is_marked(self):
        out = self.run_tool("--head", self.head, "--tsv")
        rows = {tuple(line.split("\t")[:2]): line.split("\t")[2:] for line in out.splitlines() if not line.startswith(("#", "total"))}
        self.assertEqual(["25", "18", "fell"], rows[("cognitive", "web/src/main/scala/A.scala:A.fall")])
        self.assertEqual(["14", "-", "removed (within the limit)"], rows[("cyclomatic", "web/src/main/scala/A.scala:A.gone")])
        self.assertEqual(["-", "3", "new"], rows[("inner-defs", "web/src/main/scala/B.scala:B.fresh")])
        self.assertEqual(["-", "70", "measured"], rows[("method-lines", f"{UNTOUCHED_SRC}:Untouched.table")],
                         "a new row of a source the range left unchanged was newly measured, not newly written")
        self.assertEqual(["30", "30", "moved"], rows[("cognitive", f"{OLD_SRC}:Old.run => {NEW_SRC}:Old.run")])
        self.assertEqual(["20", "20", "moved"], rows[("fanout", "services.web.Hub => services.movies.Hub")])
        self.assertEqual(["15", "12", "fell"], rows[("fanout", "services.web.Shrunk")])
        self.assertEqual(["12", "10", "fell"], rows[("design fanout", "scripts/a.py")],
                         "the design baseline's fanout is its own kind, apart from the coupling baseline's")
        self.assertNotIn(("fanout", "scripts/a.py"), rows)
        self.assertEqual(["30", "31", "rose"], rows[("distance", "services.web")])
        self.assertEqual(["4", "-", "removed (within the limit)"], rows[("ce", "services.tasktypes")])
        self.assertEqual(["12", "-", "kept as exception (quality-exceptions.tsv)"], rows[("logic-fanout", "services.kept.Big")],
                         "a row that moved from the baseline into an exception table is kept, not within the limit")
        self.assertEqual(["14", "-", "kept as exception (coupling-exemptions.tsv)"], rows[("fanout", "services.exempt.Root")],
                         "a fan-out row that moved into a coupling exemption's `class` row is kept too")
        self.assertEqual(["1", "-", "kept as exception (concurrency-exceptions.tsv)"], rows[("sync lock-use", "web/src/main/scala/L.scala")],
                         "every registered exception table is read, not a list of five")
        self.assertEqual(["1", "-", "removed (within the limit)"], rows[("sync sync-use", "web/src/main/scala/M.scala")],
                         "a row of a kind its table does not hold keeps nothing")
        self.assertEqual(["1", "-", "removed (within the limit)"], rows[("design suffix", "web/A.scala:AHandler")])
        self.assertEqual(["1", "-", "removed (within the limit)"], rows[("design abbreviation", "web/A.scala:cfg")])
        self.assertEqual(["1", "-", "removed (within the limit)"], rows[("design import-io", "scripts/x.py")])
        self.assertEqual(["-", "2", "new"], rows[("cycle-edge", "services.a->services.b")])
        self.assertNotIn(("method-lines", "web/src/main/scala/A.scala:A.fall"), rows, "an unchanged row is not listed")
        self.assertEqual(["15", "12", "fell"], rows[("js cognitive", "web/src/main/assets/js/a.js:render")])
        self.assertEqual(["2", "3", "rose"], rows[("js copies", "web/src/main/assets/js/a.js")])
        self.assertEqual(["14", "11", "fell"], rows[("swift cognitive", "ios/Kinowo/A.swift:body")])
        self.assertEqual(["200", "-", "removed (within the limit)"], rows[("shell-lines", "scripts/old.sh")],
                         "a shell tool migrated (or cut under the gate) leaves the queue")

    def test_totals_count_rows_still_over_the_limit(self):
        out = self.run_tool("--head", self.head, "--tsv")
        totals = {line.split("\t")[1]: line.split("\t")[2:] for line in out.splitlines() if line.startswith("total\t")}
        # rows before, after, sum before, after, over the limit before, after, limit
        self.assertEqual(["2", "2", "55", "48", "2", "2", "15"], totals["cognitive"])
        self.assertEqual(["3", "2", "49", "32", "3", "2", "9"], totals["fanout"])
        self.assertEqual(["1", "1", "12", "10", "1", "1", "9"], totals["design fanout"])
        self.assertEqual(["0", "1", "0", "2", "0", "1", "0"], totals["cycle-edge"])

    def test_markdown_is_a_pasteable_table(self):
        out = self.run_tool("--head", self.head)
        self.assertIn("| metric | row | before | after | change |", out)
        self.assertIn("| fanout | `services.web.Shrunk` | 15 | 12 | fell |", out)
        self.assertIn("| method-lines | 50 | 1 -> 2 | 60 -> 130 | 0 | 0 | 0 | 1 | 0 | 0 | 0 | 1 -> 2 |", out)
        self.assertIn("| cognitive | 15 | 2 -> 2 | 55 -> 48 | 1 | 0 | 0 | 0 | 0 | 0 | 1 | 2 -> 2 |", out)

    def test_measured_rows_show_a_fall_the_baselines_never_recorded(self):
        measured = os.path.join(self.dir.name, "coupling-rows.tsv")
        with open(measured, "w") as f:
            f.write(coupling("fanout\tservices.movies.Hub\t20", "fanout\tservices.web.Shrunk\t10", "distance\tservices.web\t31"))
        out = self.run_tool("--coupling-rows", measured, "--tsv")
        self.assertIn("fanout\tservices.web.Shrunk\t15\t10\tfell", out)
        self.assertNotIn("cycle-edge\tservices.a->services.b", out)

    def test_measured_js_rows_hold_only_the_production_ones(self):
        measured = os.path.join(self.dir.name, "over-limit.tsv")
        with open(measured, "w") as f:
            f.write(JS_LIMITS + "cognitive\tweb/src/main/assets/js/a.js:render\t11\n"
                    "cognitive\tpage-tests-playwright/tests/helpers.ts:firstVisibleCardIn\t11\n")
        out = self.run_tool("--js-rows", measured, "--tsv")
        self.assertIn("js cognitive\tweb/src/main/assets/js/a.js:render\t15\t11\tfell", out)
        self.assertNotIn("page-tests-playwright", out)

    def test_the_wrapper_takes_a_range(self):
        done = subprocess.run(["bash", WRAPPER, "--tsv", f"{self.base}..{self.head}"], cwd=self.repo, env=self.env,
                              capture_output=True, text=True)
        self.assertEqual(0, done.returncode, done.stderr)
        self.assertIn("fanout\tservices.web.Shrunk\t15\t12\tfell", done.stdout)


class MeasuredRowsTest(unittest.TestCase):
    def test_each_familys_rows_and_the_js_rows_outside_production_dropped(self):
        sys.path.insert(0, HERE)
        import ratchet_diff
        texts = {"quality": "cognitive\ta.scala:f\t12\n",
                 "js": "limit\tcognitive\t10\ncognitive\tweb/x.js:f\t11\ncognitive\tscripts/y.js:g\t13\n"}
        got = ratchet_diff.measured_rows(texts, lambda: ("web/",))
        self.assertEqual(got, {"quality": {("cognitive", "a.scala:f"): 12},
                               "js": {("limit", "cognitive"): 10, ("cognitive", "web/x.js:f"): 11}})

    def test_no_js_text_never_asks_for_the_production_paths(self):
        sys.path.insert(0, HERE)
        import ratchet_diff
        self.assertEqual(ratchet_diff.measured_rows({}, lambda: self.fail("asked")), {})


class RenamesInTest(unittest.TestCase):
    def test_a_rename_maps_its_source_a_copy_keeps_nothing_and_other_entries_hold_one_path(self):
        sys.path.insert(0, HERE)
        import ratchet_diff
        fields = ["M", "a.py", "R100", "old.py", "new.py", "C80", "src.py", "copy.py", "D", "gone.py", ""]
        self.assertEqual(ratchet_diff.renames_in(fields), {"old.py": "new.py"})
        self.assertEqual(ratchet_diff.renames_in([""]), {})


class ValuesTest(unittest.TestCase):
    """What the diff decides over listings and file names handed in: no git, no file."""

    def test_untouched_paths_are_the_tree_less_the_changed(self):
        import ratchet_diff
        self.assertEqual({"a", "c"}, ratchet_diff.untouched_paths("b\0", "a\0b\0c\0\0"))
        self.assertEqual({"a"}, ratchet_diff.Untouched({"a"}).paths)
        self.assertTrue(ratchet_diff.Untouched({"a", "b"}).holds("a:Owner.m"))
        self.assertFalse(ratchet_diff.Untouched({"a"}).holds("a|b"))

    def test_the_head_is_the_working_tree_only_when_a_measured_file_is_given(self):
        import ratchet_diff
        self.assertEqual("HEAD", ratchet_diff.head_ref_of("HEAD", {"design": ""}))
        self.assertIsNone(ratchet_diff.head_ref_of("HEAD", {"design": "rows.tsv"}))
        self.assertEqual({"js": "x"}, ratchet_diff.files_named({"js": "x", "design": ""}))
        self.assertEqual({}, ratchet_diff.given(None))


if __name__ == "__main__":
    unittest.main()
