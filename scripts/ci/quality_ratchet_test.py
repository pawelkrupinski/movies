#!/usr/bin/env python3
"""quality_ratchet.py: a measured row past its baseline row fails, and so does a row-less key past its kind's limit (a
NEW method over a limit) and a measure whose limit rose past the baseline's; a baseline grown in a range is refused
whatever trailer its commit carries (THE NEW-CODE RULE, 2026-12-16: every baseline only falls, a key kept on purpose is a
dated row of quality-exceptions.tsv or scala-mixed-exceptions.tsv, held to its limit), each ratchet
judged on its own rows and baseline (a limit lowered, what is past it frozen, is no rise; a clone-tokens limit
raised -- fewer clones counted -- is one); a source moved keeps its rows only when git's rename detection followed it
and no value rose; falls pass and are said; `update` writes
the baseline. QUALITY_RATCHET_UNDER_TEST names another copy of the tool (quality-ratchet-mutation-test.sh's mutants)."""

from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import ScratchRepositoryCase, scratch_git  # noqa: E402
sys.path.insert(0, os.path.join(HERE, "../ratchets_lib"))
import opt_in_kinds  # noqa: E402
TOOL = os.environ.get("QUALITY_RATCHET_UNDER_TEST") or os.path.join(HERE, "quality_ratchet.py")
COMPLEXITY = "test/resources/complexity-baseline.tsv"
LENGTH = "test/resources/length-baseline.tsv"
DUPLICATION = "test/resources/duplication-baseline.tsv"
MIXED = "test/resources/scala-mixed-baseline.tsv"
SAFETY = "test/resources/scala-safety-baseline.tsv"
TYPED_IDS = "test/resources/scala-typed-ids-baseline.tsv"
HAND_JSON = "test/resources/scala-hand-json-baseline.tsv"
VALUE_CLASS = "test/resources/scala-value-class-baseline.tsv"
POINTS = "test/resources/scala-point-markers-baseline.tsv"
CONSTRUCTION = "test/resources/scala-construction-baseline.tsv"
PORTS = "test/resources/scala-ports-baseline.tsv"
SOURCE_RULES = "test/resources/scala-source-rules-baseline.tsv"
TEST_DUPLICATION = "test/resources/test-duplication-baseline.tsv"
TEST_LENGTH = "test/resources/test-length-baseline.tsv"
FAMILY = "test/resources/scala-family-baseline.tsv"
QUALITY_EXCEPTIONS = "test/resources/quality-exceptions.tsv"

ROWS = """# a comment
limit\tcognitive\t15
limit\tcyclomatic\t10
limit\tinner-defs\t2
cognitive\ta/src/main/scala/A.scala:A.f\t20
cyclomatic\ta/src/main/scala/A.scala:A.f\t12
inner-defs\ta/src/main/scala/B.scala:B.g\t4
limit\tmethod-lines\t50
limit\tfile-lines\t800
method-lines\ta/src/main/scala/A.scala:A.f\t70
file-lines\ta/src/main/scala/A.scala\t900
limit\tcopies\t0
limit\tclone-tokens\t50
copies\ta/src/main/scala/A.scala|a/src/main/scala/B.scala\t2
limit\tmixed\t0
mixed\ta/src/main/scala/A.scala:A.f\t12
limit\tclock-reads\t1
clock-reads\ta/src/main/scala/A.scala:A.f\t2
limit\trepeat-reads\t1
repeat-reads\ta/src/main/scala/A.scala:A.f\t2
limit\tswallowed-error\t0
swallowed-error\ta/src/main/scala/A.scala:A.f\t2
limit\tpartial-call\t0
partial-call\ta/src/main/scala/A.scala\t3
limit\tboolean-parameter\t0
limit\tparameters\t6
limit\tlist-empty\t0
limit\tlist-append\t0
limit\tsuppress-warnings\t0
limit\tstring-id\t0
string-id\ta/src/main/scala/A.scala\t5
limit\thand-json\t0
hand-json\ta/src/main/scala/A.scala\t4
limit\tvalue-class-lambda\t0
value-class-lambda\ta/src/test/scala/ASpec.scala\t2
limit\tpoint-marker\t0
limit\tport-bare-impl\t0
port-bare-impl\ta/src/test/scala/ASpec.scala\t3
limit\tprivate-transport\t0
private-transport\ta/src/main/scala/A.scala\t1
limit\tport-subclass-client\t0
limit\tcatch-all\t0
catch-all\ta/src/main/scala/A.scala\t2
limit\timpl-suffix\t0
limit\tmagic-duration\t0
limit\tprintln\t0
limit\tawait-unsafe\t0
limit\traw-sql\t0
limit\tpool-creation\t0
limit\tloop-query\t0
limit\tdefault-boolean\t0
limit\tdefault-collaborator\t0
limit\tconstruction-io\t0
construction-io\ta/src/main/scala/A.scala:A$\t2
limit\ttest-clone-lines\t0
limit\ttest-clone-tokens\t50
test-clone-lines\ta/src/test/scala/ASpec.scala\t2
test-clone-lines\ta/src/test/scala/BSpec.scala\t3
limit\ttest-method-lines\t50
test-method-lines\ta/src/test/scala/ASpec.scala:ASpec.long\t80
limit\tfamily\t10
limit\tfamily-clones\t0
limit\tfamily-concepts\t0
limit\tfamily-bypass\t0
limit\tfamily-over-limit\t0
limit\tfamily-drift\t0
family\ttools.Clean\t4
family\ttools.Fetch\t17
family-clones\ttools.Fetch\t3
family-drift\ttools.Fetch\t2
"""


# every opt-in kind, its limit and one frozen source (scripts/ratchets_lib/opt_in_kinds.py)
ROWS += "".join(f"limit\t{kind}\t0\n{kind}\ta/src/main/scala/A.scala\t2\n" for kind in opt_in_kinds.KINDS)
OPT_IN_BASELINES = tuple(entry.baseline for entry in opt_in_kinds.OPT_INS)


def rows(*extra: str, drop: tuple = ()) -> str:
    kept = [line for line in ROWS.splitlines() if not any(line.startswith(d) for d in drop)]
    return "\n".join(kept + list(extra)) + "\n"


class QualityRatchetTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.base = self.commit({COMPLEXITY: ROWS, LENGTH: ROWS, DUPLICATION: ROWS, MIXED: ROWS, SAFETY: ROWS, TYPED_IDS: ROWS, HAND_JSON: ROWS, VALUE_CLASS: ROWS, **dict.fromkeys(OPT_IN_BASELINES, ROWS), POINTS: ROWS, CONSTRUCTION: ROWS, TEST_DUPLICATION: ROWS, TEST_LENGTH: ROWS, PORTS: ROWS, SOURCE_RULES: ROWS, FAMILY: ROWS}, "base")

    def run_tool(self, command, current, *extra, tool=None):
        path = os.path.join(self.dir.name, "current.tsv")
        with open(path, "w") as f:
            f.write(current)
        done = self.run_python(tool or TOOL, command, "--current", path, *extra)
        return done.returncode, done.stdout + done.stderr

    def check(self, current, rng=None):
        return self.run_tool("check", current, *(["--range", rng] if rng else []))

    def assert_fails(self, current, *said, rng=None):
        rc, out = self.check(current, rng)
        self.assertEqual(1, rc, out)
        for s in said:
            self.assertIn(s, out)

    def assert_passes(self, current, rng=None):
        rc, out = self.check(current, rng)
        self.assertEqual(0, rc, out)
        return out

    def assert_only_unrecorded(self, current, *said, **kwargs):
        """Refused by THE FALL LOCK alone (2026-11-28): within every row, but a fall or a re-key the baseline does not
        record yet -- what `update` then writes, and the check passes."""
        rc, out = self.check(current, **kwargs)
        self.assertEqual(1, rc, out)
        self.assertIn("UNRECORDED", out)
        for refusal in ("GREW", "past the limit", "past its", "ADMITS", "REFUSED"):
            self.assertNotIn(refusal, out)
        for s in said:
            self.assertIn(s, out)
        return out

    # ── the measured rows against the baseline ──

    def test_a_run_of_the_tool_writes_no_bytecode_beside_it(self):
        """Run 45013308331 (2026-11-22): every run of the tool wrote its import's bytecode into the checkout's
        scripts/ci/__pycache__/, and run-script-tests' tree check failed the landing check on a fresh checkout."""
        import shutil
        tools = os.path.join(self.dir.name, "tools")
        os.makedirs(tools)
        for name in ("quality_ratchet.py", "trailers.py"):
            shutil.copy(os.path.join(os.path.dirname(TOOL), name), tools)
        self.run_tool("check", "", tool=os.path.join(tools, "quality_ratchet.py"))
        self.assertFalse(os.path.exists(os.path.join(tools, "__pycache__")), "the tool's run left bytecode beside it")

    def test_the_baseline_itself_passes(self):
        out = self.assert_passes(ROWS)
        self.assertIn("complexity: within", out)
        self.assertIn("length: within", out)
        self.assertIn("duplication: within", out)

    def test_a_new_method_over_a_limit_fails(self):
        self.assert_fails(rows("cognitive\ta/src/main/scala/C.scala:C.h\t16"),
                          "cognitive a/src/main/scala/C.scala:C.h: 16, past the limit 15 (no baseline row)")

    def test_a_new_method_with_too_many_inner_defs_fails(self):
        self.assert_fails(rows("inner-defs\ta/src/main/scala/C.scala:C.h\t3"), "inner-defs a/src/main/scala/C.scala:C.h: 3")

    # A move: the baseline's sources committed, then `git mv`d (or replaced) in a commit of their own -- git's rename
    # detection, over the repository's history, is what pairs a vanished row with its new key.
    A_OLD, A_NEW = "a/src/main/scala/A.scala", "b/src/main/scala/x/A.scala"
    A_SOURCE = "".join(f"object A {{ def f{i}(x: Int): Int = x * {i} + {i * 7} }}\n" for i in range(30))
    MOVED = ("cognitive\tb/src/main/scala/x/A.scala:A.f\t20", "cyclomatic\tb/src/main/scala/x/A.scala:A.f\t12",
             "method-lines\tb/src/main/scala/x/A.scala:A.f\t70", "file-lines\tb/src/main/scala/x/A.scala\t900",
             "copies\ta/src/main/scala/B.scala|b/src/main/scala/x/A.scala\t2")
    MOVED_FROM = ("cognitive\ta/src/main/scala/A", "cyclomatic\ta/", "method-lines\ta/", "file-lines\ta/", "copies\ta/")

    def move_a(self, new_text=None):
        """A.scala and B.scala committed, then A.scala moved to package x: `git mv` (new_text None), or deleted and an
        unrelated source of the same name written there."""
        self.commit({self.A_OLD: self.A_SOURCE, "a/src/main/scala/B.scala": "object B\n"}, "the sources")
        if new_text is None:
            os.makedirs(os.path.dirname(os.path.join(self.repo, self.A_NEW)), exist_ok=True)
            scratch_git(self.repo, "mv", self.A_OLD, self.A_NEW)
            scratch_git(self.repo, "commit", "-qm", "move A to package x")
        else:
            os.remove(os.path.join(self.repo, self.A_OLD))
            self.commit({self.A_NEW: new_text}, "drop A, write another A in package x")
        return scratch_git(self.repo, "rev-parse", "HEAD")

    def test_a_source_moved_to_another_package_keeps_its_rows(self):
        self.move_a()
        moved = rows(*self.MOVED, drop=self.MOVED_FROM)
        self.assert_only_unrecorded(moved)
        head = self.commit({COMPLEXITY: moved, LENGTH: moved, DUPLICATION: moved}, "the baselines follow the move")
        self.assert_passes(moved, rng=f"{self.base}..{head}")

    def test_a_moved_source_lowering_a_value_keeps_its_rows(self):
        self.move_a()
        self.assert_only_unrecorded(rows("cognitive\tb/src/main/scala/x/A.scala:A.f\t18", drop=("cognitive\ta/src/main/scala/A",)))

    def test_a_moved_source_growing_fails(self):
        # THE MOVE LOOPHOLE: a source moved and one method's score raised, no trailer -- a rise, not a move
        self.move_a()
        raised = rows("cognitive\tb/src/main/scala/x/A.scala:A.f\t21", drop=("cognitive\ta/src/main/scala/A",))
        self.assert_fails(raised, "cognitive b/src/main/scala/x/A.scala:A.f: 21, past the limit 15 (no baseline row)")
        for kind, row in (("method-lines", "method-lines\tb/src/main/scala/x/A.scala:A.f\t71"),
                          ("file-lines", "file-lines\tb/src/main/scala/x/A.scala\t901"),
                          ("copies", "copies\ta/src/main/scala/B.scala|b/src/main/scala/x/A.scala\t3")):
            self.assert_fails(rows(row, drop=(f"{kind}\ta/",)), row.split("\t")[1])
        # ...and a copy beside the original is no move: the original is still measured
        self.assert_fails(rows("cognitive\tb/src/main/scala/x/A.scala:A.f\t20"), "b/src/main/scala/x/A.scala:A.f: 20")
        # ...and recorded in the baselines with no trailer, the growth fails the range
        head = self.commit({COMPLEXITY: raised}, "move A, a hairier A.f")
        self.assert_fails(raised, "cognitive b/src/main/scala/x/A.scala:A.f raised <=15 -> 21", rng=f"{self.base}..{head}")

    def test_a_renamed_source_carries_its_ports_row_but_a_rise_in_the_move_is_refused(self):
        """2026-12-14, batches #267/#268: a spec renamed (MonitoringHttpFetchSpec -> UptimeSamplingSpec) keeps its ports row at or
        below its value; the same rename gaining a bare HttpFetch is a rise, refused as a new source's row."""
        self.move_a()
        carried = rows(f"private-transport\t{self.A_NEW}\t1", drop=("private-transport\ta/",))
        self.assert_only_unrecorded(carried)
        raised = rows(f"private-transport\t{self.A_NEW}\t2", drop=("private-transport\ta/",))
        self.assert_fails(raised, f"private-transport {self.A_NEW}: 2, past the limit 0 (no baseline row)")

    def test_a_same_named_source_git_does_not_call_a_rename_is_no_move(self):
        self.move_a("".join(f"object A {{ val other{i} = \"{i}\" }}\n" for i in range(30)))
        unrelated = rows(*self.MOVED[:2], drop=self.MOVED_FROM[:2])
        self.assert_fails(unrelated, "cognitive b/src/main/scala/x/A.scala:A.f: 20, past the limit 15 (no baseline row)")
        head = self.commit({COMPLEXITY: unrelated}, "the baseline re-keyed")
        self.assert_fails(unrelated, "cognitive b/src/main/scala/x/A.scala:A.f raised <=15 -> 20", rng=f"{self.base}..{head}")

    def test_a_moved_source_keeps_only_its_own_method_names(self):
        self.move_a()
        self.assert_fails(rows("cognitive\tb/src/main/scala/x/A.scala:A.renamed\t20", drop=("cognitive\ta/src/main/scala/A",)),
                          "A.renamed: 20, past the limit 15")

    def test_a_frozen_method_rising_fails(self):
        self.assert_fails(rows("cyclomatic\ta/src/main/scala/A.scala:A.f\t13", drop=("cyclomatic\ta/",)),
                          "cyclomatic a/src/main/scala/A.scala:A.f: 13, past its baseline 12")

    def test_a_frozen_method_at_its_row_passes(self):
        self.assert_passes(ROWS)

    def test_a_measure_whose_limit_rose_fails(self):
        self.assert_fails(rows("limit\tcognitive\t25", drop=("limit\tcognitive",)),
                          "the measure's cognitive limit 25 is past the baseline's 15")

    def test_an_unrecorded_fall_is_refused_naming_the_update(self):
        """THE FALL LOCK (2026-11-28): a fall the baseline does not record is headroom to creep back -- refused."""
        rc, out = self.check(rows("cognitive\ta/src/main/scala/A.scala:A.f\t18", drop=("cognitive\ta/", "inner-defs")))
        self.assertEqual(1, rc, out)
        self.assertIn("COMPLEXITY FELL BELOW test/resources/complexity-baseline.tsv, UNRECORDED (2 rows)", out)
        self.assertIn("run `scripts/quality-report --update`", out)
        self.assertIn("cognitive a/src/main/scala/A.scala:A.f 20 -> 18", out)
        self.assertIn("inner-defs a/src/main/scala/B.scala:B.g 4 -> within the limit", out)

    def test_a_new_long_method_fails(self):
        self.assert_fails(rows("method-lines\ta/src/main/scala/C.scala:C.h\t51"),
                          "LENGTH GREW", "method-lines a/src/main/scala/C.scala:C.h: 51, past the limit 50 (no baseline row)")

    def test_a_new_long_file_fails(self):
        self.assert_fails(rows("file-lines\ta/src/main/scala/C.scala\t801"),
                          "file-lines a/src/main/scala/C.scala: 801, past the limit 800 (no baseline row)")

    def test_a_frozen_file_growing_fails_and_shrinking_is_refused_until_recorded(self):
        self.assert_fails(rows("file-lines\ta/src/main/scala/A.scala\t901", drop=("file-lines\ta/",)),
                          "file-lines a/src/main/scala/A.scala: 901, past its baseline 900")
        out = self.assert_only_unrecorded(rows("file-lines\ta/src/main/scala/A.scala\t850", drop=("file-lines\ta/",)))
        self.assertIn("file-lines a/src/main/scala/A.scala 900 -> 850", out)

    def test_a_new_clone_group_fails(self):
        self.assert_fails(rows("copies\ta/src/main/scala/C.scala|a/src/main/scala/D.scala\t2"), "DUPLICATION GREW",
                          "copies a/src/main/scala/C.scala|a/src/main/scala/D.scala: 2, past the limit 0 (no baseline row)")

    def test_a_clone_group_gaining_a_copy_fails(self):
        self.assert_fails(rows("copies\ta/src/main/scala/A.scala|a/src/main/scala/B.scala\t3", drop=("copies\ta/",)),
                          "copies a/src/main/scala/A.scala|a/src/main/scala/B.scala: 3, past its baseline 2")
        # a copy in a third file: another file set, a new row
        self.assert_fails(rows("copies\ta/src/main/scala/A.scala|a/src/main/scala/B.scala|a/src/main/scala/C.scala\t3",
                               drop=("copies\ta/",)), "a/src/main/scala/C.scala: 3, past the limit 0")

    def test_an_extracted_clone_is_a_fall(self):
        out = self.assert_only_unrecorded(rows(drop=("copies\ta/",)))
        self.assertIn("copies a/src/main/scala/A.scala|a/src/main/scala/B.scala 2 -> within the limit", out)

    def test_one_ratchet_can_be_checked_alone(self):
        rc, out = self.run_tool("check", rows("file-lines\ta/src/main/scala/C.scala\t801"), "--ratchet", "complexity")
        self.assertEqual(0, rc, out)
        self.assertNotIn("length", out)

    # ── the baseline's growth over a range ──

    def test_a_grown_baseline_without_a_trailer_fails(self):
        grown = rows("cognitive\ta/src/main/scala/C.scala:C.h\t16")
        head = self.commit({COMPLEXITY: grown}, "a hairy method")
        self.assert_fails(grown, "THE COMPLEXITY BASELINE GREW", "cognitive a/src/main/scala/C.scala:C.h raised <=15 -> 16",
                          rng=f"{self.base}..{head}")

    def test_a_new_mixed_method_fails_and_no_trailer_admits_its_row(self):
        mixed = rows("mixed\ta/src/main/scala/B.scala:B.g\t3")
        self.assert_fails(mixed, "MIXED GREW", "B.scala:B.g")
        bare = self.commit({MIXED: mixed}, "a decision beside its IO")
        self.assert_fails(mixed, "THE MIXED BASELINE GREW", rng=f"{self.base}..{bare}")

    def test_a_new_double_clock_read_fails_and_no_trailer_admits_its_row(self):
        twice = rows("clock-reads\ta/src/main/scala/B.scala:B.g\t2")
        self.assert_fails(twice, "MIXED GREW", "clock-reads a/src/main/scala/B.scala:B.g")
        bare = self.commit({MIXED: twice}, "a second read of the clock")
        self.assert_fails(twice, "THE MIXED BASELINE GREW", rng=f"{self.base}..{bare}")

    def test_a_new_repeated_read_fails_and_no_trailer_admits_its_row(self):
        twice = rows("repeat-reads\ta/src/main/scala/B.scala:B.g\t2")
        self.assert_fails(twice, "MIXED GREW", "repeat-reads a/src/main/scala/B.scala:B.g")
        bare = self.commit({MIXED: twice}, "a second fetch of one source")
        self.assert_fails(twice, "THE MIXED BASELINE GREW", rng=f"{self.base}..{bare}")

    def test_a_new_test_clone_group_fails_and_no_trailer_admits_it(self):
        """The owner, 2026-12-09, "add ratchets and start fixing the code": the Scala TEST files' clone lines (ratchets.quality.TestClones)
        are frozen per file. A new file with clones, or a file gaining clone lines, is refused, a fall must be recorded, and no
        trailer admits a rise: a file kept on purpose is a `test-clone-lines` row of the exceptions table."""
        spec = "a/src/test/scala/ASpec.scala"
        grown = rows("test-clone-lines\ta/src/test/scala/CSpec.scala\t2")
        self.assert_fails(grown, "TEST-DUPLICATION GREW", "test-clone-lines a/src/test/scala/CSpec.scala: 2, past the limit 0")
        risen = rows(f"test-clone-lines\t{spec}\t3", drop=(f"test-clone-lines\t{spec}\t",))
        self.assert_fails(risen, f"test-clone-lines {spec}: 3, past its baseline 2")
        fell = rows(drop=(f"test-clone-lines\t{spec}\t",))
        self.assert_only_unrecorded(fell, f"test-clone-lines {spec} 2 -> within the limit")
        trailed = self.commit({TEST_DUPLICATION: grown}, "a copied fixture\n\nDuplication: nobody may admit this\n")
        self.assert_fails(grown, "THE TEST-DUPLICATION BASELINE GREW", rng=f"{self.base}..{trailed}")
        self.commit({TEST_DUPLICATION: ROWS}, "back")
        self.commit({"test/resources/scala-mixed-exceptions.tsv":
                     "test-clone-lines\ta/src/test/scala/CSpec.scala\t2026-12-09\twhy\t2\n"}, "keep one")
        self.assert_passes(grown)

    def test_a_new_long_test_method_fails_and_no_trailer_admits_it_an_exception_row_does(self):
        """The owner, 2026-12-16, "make it a rule for new code": a Scala TEST method past the production 50-line limit is frozen
        (ratchets.quality.TestClones). A new one, or a frozen one growing, is refused, a fall must be recorded, no trailer admits a
        rise, and a dated `test-method-lines` row of quality-exceptions.tsv holds a kept one to its limit."""
        frozen, new = "a/src/test/scala/ASpec.scala:ASpec.long", "a/src/test/scala/BSpec.scala:BSpec.setUp"
        grown = rows(f"test-method-lines\t{new}\t51")
        self.assert_fails(grown, "TEST-LENGTH GREW", f"test-method-lines {new}: 51, past the limit 50")
        self.assert_passes(rows(f"test-method-lines\t{new}\t50"))
        self.assert_fails(rows(f"test-method-lines\t{frozen}\t81", drop=(f"test-method-lines\t{frozen}",)),
                          f"test-method-lines {frozen}: 81, past its baseline 80")
        self.assert_only_unrecorded(rows(f"test-method-lines\t{frozen}\t70", drop=(f"test-method-lines\t{frozen}",)),
                                    f"test-method-lines {frozen} 80 -> 70")
        trailed = self.commit({TEST_LENGTH: grown}, "a long setup\n\nLength: nobody may admit this\n")
        self.assert_fails(grown, "THE TEST-LENGTH BASELINE GREW", rng=f"{self.base}..{trailed}")
        self.commit({TEST_LENGTH: ROWS}, "back")
        self.commit({QUALITY_EXCEPTIONS: f"test-method-lines\t{new}\t2026-12-16\tscenario table: the whole matrix of cities"
                                         " and days the spec walks, read top to bottom\t51\n"}, "keep one")
        self.assert_passes(grown)

    def test_a_new_construction_io_fails_no_trailer_admits_it_an_exception_row_does(self):
        """CLAUDE.md, "No IO at construction" (2026-12-09): a type newly reaching IO while built is refused, a frozen one may
        not rise, and a fall must be recorded; no trailer admits a row (2026-12-16), a type kept on purpose is in the exceptions."""
        built = rows("construction-io\ta/src/main/scala/B.scala:B\t1")
        self.assert_fails(built, "CONSTRUCTION GREW", "construction-io a/src/main/scala/B.scala:B")
        risen = rows("construction-io\ta/src/main/scala/A.scala:A$\t3", drop=("construction-io\ta/",))
        self.assert_fails(risen, "construction-io a/src/main/scala/A.scala:A$: 3, past its baseline 2")
        fell = rows("construction-io\ta/src/main/scala/A.scala:A$\t1", drop=("construction-io\ta/",))
        self.assert_only_unrecorded(fell, "construction-io a/src/main/scala/A.scala:A$ 2 -> 1")
        bare = self.commit({CONSTRUCTION: built}, "a clock read in a body")
        self.assert_fails(built, "THE CONSTRUCTION BASELINE GREW", rng=f"{self.base}..{bare}")
        restored = self.commit({CONSTRUCTION: ROWS}, "back")
        trailed = self.commit({CONSTRUCTION: built}, "a clock read in a body\n\nDesign: the old escape, no longer one")
        self.assert_fails(built, "THE CONSTRUCTION BASELINE GREW", "no trailer admits a rise", rng=f"{restored}..{trailed}")
        self.commit({CONSTRUCTION: ROWS}, "back")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": "construction-io\ta/src/main/scala/B.scala:B\t2026-12-09\twhy\t1\n"},
                    "keep one")
        self.assert_passes(built)

    # THE FAMILY RATCHET (CLAUDE.md, "A family of implementations is reviewed as one"; the owner, 2026-12-15: every family
    # frozen, a rise refused outright -- no trailer and no `update` admits one; a family kept on purpose is a dated exception row)

    def test_a_frozen_family_s_rise_or_fall_is_held(self):
        risen = rows("family-drift\ttools.Fetch\t3", drop=("family-drift\t",))
        self.assert_fails(risen, "family-drift tools.Fetch: 3, past its baseline 2")
        fell = rows("family\ttools.Fetch\t14", "family-clones\ttools.Fetch\t2", drop=("family\ttools.Fetch", "family-clones\t"))
        self.assert_only_unrecorded(fell, "family tools.Fetch 17 -> 14")

    def test_a_below_limit_family_whose_score_rises_is_refused(self):
        """A clean family is frozen too (2026-12-15): its score may not drift up to the work list's line unseen."""
        self.assert_fails(rows("family\ttools.Clean\t6", drop=("family\ttools.Clean",)), "family tools.Clean: 6, past its baseline 4")
        rc, out = self.run_tool("update", rows("family\ttools.Clean\t6", drop=("family\ttools.Clean",)), "--ratchet", "family")
        self.assertEqual(1, rc, out)
        self.assertIn("refusing to record a rise", out)

    def test_a_design_trailer_no_longer_admits_a_family_rise(self):
        risen = rows("family\ttools.Clean\t6", drop=("family\ttools.Clean",))
        trailed = self.commit({FAMILY: risen}, "a copied predicate, said\n\nDesign: the clean family's fold is its own lane\n")
        self.assert_fails(risen, "THE FAMILY BASELINE GREW", "no trailer admits a rise", rng=f"{self.base}..{trailed}")
        grown = rows("family\tservices.Store\t12", "family-concepts\tservices.Store\t2")
        self.commit({FAMILY: ROWS}, "back")
        added = self.commit({FAMILY: grown}, "a fifth classifier, said\n\nDesign: the store family's fold is its own lane\n")
        self.assert_fails(grown, "family services.Store raised <=10 -> 12", "no trailer admits a rise", rng=f"{trailed}..{added}")

    def test_a_dated_exception_row_admits_a_family_past_the_limit_and_its_components(self):
        grown = rows("family\tservices.Store\t12", "family-concepts\tservices.Store\t2",
                     "family\ttools.Clean\t6", "family-clones\ttools.Clean\t1", drop=("family\ttools.Clean",))
        self.commit({"test/resources/scala-mixed-exceptions.tsv": "family\tservices.Store\t2026-12-15\twhy\t12\n"
                     "family\ttools.Clean\t2026-12-15\twhy\t6\n"}, "keep two")
        self.assert_only_unrecorded(grown, "family tools.Clean 4 -> within the limit")
        rc, out = self.run_tool("update", grown, "--ratchet", "family")
        self.assertEqual(0, rc, out)
        self.assert_passes(grown)

    def test_a_new_family_above_the_limit_is_refused(self):
        grown = rows("family\tservices.Store\t12", "family-concepts\tservices.Store\t2")
        self.assert_fails(grown, "FAMILY GREW", "family services.Store: 12, past the limit 10")
        rc, out = self.run_tool("update", grown, "--ratchet", "family")
        self.assertEqual(1, rc, out)
        self.assertIn("refusing to record a rise", out)

    def test_a_new_family_within_the_limit_is_recorded_with_its_components(self):
        """A brand-new family gets its rows, components and all, while its score is at or below the limit; until they are
        recorded the check refuses it, as an unrecorded fall: every family is frozen."""
        new = rows("family\tservices.Store\t8", "family-concepts\tservices.Store\t1")
        self.assert_only_unrecorded(new, "family services.Store new at 8", "family-concepts services.Store new at 1")
        rc, out = self.run_tool("update", new, "--ratchet", "family")
        self.assertEqual(0, rc, out)
        recorded = self.commit({FAMILY: open(os.path.join(self.repo, FAMILY)).read()}, "a new family, recorded")
        self.assert_passes(new, rng=f"{self.base}..{recorded}")

    def test_a_vanished_family_at_zero_must_be_recorded_gone(self):
        self.commit({FAMILY: rows("family\ttools.Gone\t0")}, "a clean family frozen")
        self.assert_only_unrecorded(ROWS, "family tools.Gone 0 -> gone")

    def test_a_renamed_family_root_carries_its_rows_but_a_rise_in_the_move_is_refused(self):
        """Families reshape (2026-12-15): a root git renames -- moved to another package, or renamed in place -- carries its
        rows to the new name at or below their values; a rise in the move is refused, never read as a new family."""
        old, new = "a/src/main/scala/tools/Fetch.scala", "a/src/main/scala/tools/net/Fetcher.scala"
        self.commit({old: "package tools\n\n" + self.A_SOURCE}, "the root")
        os.makedirs(os.path.dirname(os.path.join(self.repo, new)), exist_ok=True)
        scratch_git(self.repo, "mv", old, new)
        scratch_git(self.repo, "commit", "-qm", "rename the root")
        moved = ("family\ttools.net.Fetcher\t17", "family-clones\ttools.net.Fetcher\t3", "family-drift\ttools.net.Fetcher\t2")
        self.assert_only_unrecorded(rows(*moved, drop=("family\ttools.Fetch", "family-clones\t", "family-drift\t")))
        lowered = ("family\ttools.net.Fetcher\t9", "family-clones\ttools.net.Fetcher\t4")
        self.assert_fails(rows(*lowered, drop=("family\ttools.Fetch", "family-clones\t", "family-drift\t")),
                          "family-clones tools.net.Fetcher: 4, past the limit 0 (no baseline row)")

    def test_a_key_the_mixed_exceptions_hold_is_theirs_not_the_baselines(self):
        """THE SCALA MIXED EXCEPTIONS (2026-12-09): a mixed method or clock-read call chain kept on purpose is held by its
        table row (mixed_exceptions.py), so the baseline has none: a new one passes the ratchet, and `update` writes no row
        for it; an excepted key still in the baseline is a fall the update records."""
        table = ("mixed\ta/src/main/scala/B.scala:B.g\t2026-12-09\twhy\t3\n"
                 "clock-reads\ta/src/main/scala/A.scala:A.f\t2026-12-09\twhy\t2\n")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": table}, "except two")
        current = rows("mixed\ta/src/main/scala/B.scala:B.g\t3")
        self.assert_only_unrecorded(current, "clock-reads a/src/main/scala/A.scala:A.f 2 -> within the limit")
        rc, out = self.run_tool("update", current, "--ratchet", "mixed")
        self.assertEqual(0, rc, out)
        with open(os.path.join(self.repo, MIXED)) as f:
            written = f.read()
        self.assertNotIn("B.scala:B.g", written)
        self.assertNotIn("clock-reads\ta/src/main/scala/A.scala:A.f", written)
        self.assertIn("mixed\ta/src/main/scala/A.scala:A.f\t12", written)
        self.assert_passes(current)

    def test_a_clone_group_and_a_repeat_read_the_exceptions_hold_are_theirs_too(self):
        """2026-12-09: the table also holds `copies` clone groups and `repeat-reads` chains, so a new group the table holds
        passes the duplication ratchet; one it does not hold is still a new group, refused."""
        group = "a/src/main/scala/C.scala|a/src/main/scala/D.scala"
        current = rows(f"copies\t{group}\t2")
        self.assert_fails(current, "DUPLICATION GREW", group)
        table = (f"copies\t{group}\t2026-12-09\twhy\t2\n"
                 "repeat-reads\ta/src/main/scala/B.scala:B.g\t2026-12-09\twhy\t2\n")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": table}, "except a clone group and a repeated read")
        self.assert_passes(rows(f"copies\t{group}\t2", "repeat-reads\ta/src/main/scala/B.scala:B.g\t2"))

    def test_no_trailer_admits_a_new_mixed_clock_or_repeat_read_row_an_exception_row_does(self):
        """The owner, 2026-12-16 ("fix all or exempt with reason"; new code never adds a frozen row): a `mixed`, `clock-reads` or
        `repeat-reads` row added to the baseline is refused even WITH the `Design:` trailer that used to admit it; the method kept
        on purpose is a dated row of the exceptions table, which takes it out of the baseline's rows."""
        for kind in ("mixed", "clock-reads", "repeat-reads"):
            with self.subTest(kind=kind):
                grown = rows(f"{kind}\ta/src/main/scala/B.scala:B.g\t3")
                rc, out = self.run_tool("update", grown, "--ratchet", "mixed")
                self.assertEqual(1, rc, out)
                self.assertIn("refusing to record a rise", out)
                before = self.commit({"README": kind}, "before")
                head = self.commit({MIXED: grown}, "the claim's compare-and-set\n\nDesign: the adapter's one atomic call")
                self.assert_fails(grown, "THE MIXED BASELINE GREW", "no trailer admits a rise",
                                  f"{kind} a/src/main/scala/B.scala:B.g raised", rng=f"{before}..{head}")
                self.commit({MIXED: ROWS}, "back")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": "mixed\ta/src/main/scala/B.scala:B.g\t2026-12-16\twhy\t3\n"}, "keep one")
        self.assert_passes(rows("mixed\ta/src/main/scala/B.scala:B.g\t3"))

    def test_a_safety_row_added_is_refused_whatever_the_trailer(self):
        """The safety baseline (2026-12-09) only falls: a new swallowed error or partial call is fixed, or kept as a dated
        exception row; no trailer, `Design:` included, admits one."""
        grown = rows("swallowed-error\ta/src/main/scala/B.scala:B.g\t1", "partial-call\ta/src/main/scala/A.scala\t4",
                     drop=("partial-call\ta/",))
        head = self.commit({SAFETY: grown}, "swallow one\n\nDesign: no trailer admits it")
        self.assert_fails(grown, "B.scala:B.g", "partial-call a/src/main/scala/A.scala raised 3 -> 4", rng=f"{self.base}..{head}")

    def test_a_list_idiom_is_refused_whatever_the_trailer_or_exception_row(self):
        """The list idioms (the owner, 2026-12-13: "drop this to zero"): a `List.empty` or an append to a List is fixed; no
        trailer and, unlike the other safety kinds, no exception row admits one."""
        grown = rows("list-empty\ta/src/test/scala/B.scala\t1", "list-append\tproject/C.scala\t1")
        table = "list-empty\ta/src/test/scala/B.scala\t2026-12-13\twhy\t1\n"
        head = self.commit({SAFETY: grown, "test/resources/scala-mixed-exceptions.tsv": table},
                           "an empty List\n\nDesign: no trailer admits it")
        self.assert_fails(grown, "list-empty a/src/test/scala/B.scala", "list-append project/C.scala", rng=f"{self.base}..{head}")

    def test_a_suppression_is_refused_whatever_the_trailer(self):
        """The library's v0.53.0 `suppress-warnings` kind (the owner, 2026-12-25): a `@SuppressWarnings` or `@nowarn` row rising is refused."""
        grown = rows("suppress-warnings\ta/src/test/scala/B.scala\t1")
        head = self.commit({SAFETY: grown}, "a nowarn\n\nDesign: no trailer admits it")
        self.assert_fails(grown, "suppress-warnings a/src/test/scala/B.scala", rng=f"{self.base}..{head}")

    def test_a_suppression_the_suppress_warnings_table_holds_is_its_own(self):
        """The library's v0.56.0 table: a dated row holds the file's `@nowarn` count at its limit, so the safety row needs no baseline."""
        table = "suppress-warnings\ta/src/test/scala/B.scala\t2026-12-25\told-ref compatibility file: one of two imports is always unused\t1\n"
        self.commit({"test/resources/suppress-warnings-exceptions.tsv": table}, "except a nowarn")
        self.assert_passes(rows("suppress-warnings\ta/src/test/scala/B.scala\t1"))

    def test_a_safety_key_the_exceptions_hold_is_theirs(self):
        table = "partial-call\ta/src/main/scala/B.scala\t2026-12-09\twhy\t2\n"
        self.commit({"test/resources/scala-mixed-exceptions.tsv": table}, "except a codec")
        self.assert_passes(rows("partial-call\ta/src/main/scala/B.scala\t2"))

    def test_a_string_id_added_is_refused_whatever_the_trailer_a_fall_is_recorded(self):
        """The typed-ids baseline (2026-12-09) only falls: a new string id is typed, or a wire shape kept as a dated exception row."""
        grown = rows("string-id\ta/src/main/scala/B.scala\t1")
        head = self.commit({TYPED_IDS: grown}, "a stringly id\n\nDesign: no trailer admits it")
        self.assert_fails(grown, "B.scala", rng=f"{self.base}..{head}")
        fell = rows("string-id\ta/src/main/scala/A.scala\t2", drop=("string-id\ta/",))
        head = self.commit({TYPED_IDS: fell}, "type the film ids")
        self.assert_passes(fell, rng=f"{head}~1..{head}")

    def test_a_port_link_added_is_refused_whatever_the_trailer_a_fall_is_recorded(self):
        """The ports baseline (the owner, 2026-12-14) only falls, over test code too: a new source extending the bare HttpFetch,
        building its own transport or subclassing the port is refused, and no trailer admits it; a fall is recorded."""
        for added in (rows("port-bare-impl\ta/src/test/scala/BSpec.scala\t1"), rows("private-transport\ta/src/main/scala/B.scala\t1"),
                      rows("port-subclass-client\ta/src/main/scala/BClient.scala\t1")):
            head = self.commit({PORTS: added}, "a private link\n\nDesign: no trailer admits it")
            self.assert_fails(added, "a/src/", rng=f"{self.base}..{head}")
        raised = rows("port-bare-impl\ta/src/test/scala/ASpec.scala\t4", drop=("port-bare-impl\ta/",))
        self.assert_fails(raised, "port-bare-impl a/src/test/scala/ASpec.scala: 4, past its baseline 3")
        fell = rows("port-bare-impl\ta/src/test/scala/ASpec.scala\t1", drop=("port-bare-impl\ta/",))
        head = self.commit({PORTS: fell}, "the spec's stubs are ScriptedByUrlHttpFetch")
        self.assert_passes(fell, rng=f"{head}~1..{head}")

    def test_a_source_rule_added_or_raised_is_refused_whatever_the_trailer_a_kept_one_is_the_tables(self):
        """The source-rules baseline (ratchets.quality.SourceRules, frozen 2026-12-25 by its introduction) only falls: a new
        source's catch-all, pool or loop query is refused and no trailer admits it; a fall is recorded; a pool whose shutdown is
        verified is a dated row of scala-mixed-exceptions.tsv, which then holds it."""
        for added in (rows("catch-all\ta/src/main/scala/B.scala\t1"), rows("pool-creation\ta/src/main/scala/B.scala\t1")):
            head = self.commit({SOURCE_RULES: added}, "a new site\n\nDesign: no trailer admits it")
            self.assert_fails(added, "B.scala", rng=f"{self.base}..{head}")
        raised = rows("catch-all\ta/src/main/scala/A.scala\t3", drop=("catch-all\ta/",))
        self.assert_fails(raised, "catch-all a/src/main/scala/A.scala: 3, past its baseline 2")
        fell = rows("catch-all\ta/src/main/scala/A.scala\t1", drop=("catch-all\ta/",))
        head = self.commit({SOURCE_RULES: fell}, "NonFatal in A")
        self.assert_passes(fell, rng=f"{head}~1..{head}")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": "pool-creation\ta/src/main/scala/C.scala\t2026-12-25\twhy\t1\n"}, "a verified pool")
        self.assert_passes(rows("catch-all\ta/src/main/scala/A.scala\t1", "pool-creation\ta/src/main/scala/C.scala\t1", drop=("catch-all\ta/",)))

    def test_a_default_argument_added_is_refused_whatever_the_trailer_a_data_case_class_is_the_tables(self):
        """The default-* kinds of the source-rules baseline (the library's v0.50.0, frozen 2026-12-25 by its introduction) only fall: a new
        source's Boolean or collaborator default is refused and no trailer admits it; a data case class named like a role
        (the measure's known false positive) is a dated row of scala-mixed-exceptions.tsv, which then holds it."""
        self.commit({"test/resources/scala-mixed-exceptions.tsv": "default-collaborator\ta/src/main/scala/C.scala\t2026-12-25\twhy\t1\n"}, "a data Service")
        self.assert_passes(rows("default-collaborator\ta/src/main/scala/C.scala\t1"))
        for kind in ("default-boolean", "default-collaborator"):
            added = rows(f"{kind}\ta/src/main/scala/B.scala\t1")
            head = self.commit({SOURCE_RULES: added}, "a new default\n\nDesign: no trailer admits it")
            self.assert_fails(added, f"{kind} a/src/main/scala/B.scala", rng=f"{self.base}..{head}")

    def test_a_kind_new_to_the_source_rules_baseline_is_opted_in_with_its_limit_row(self):
        """A kind the base's baseline held no `limit` row of is opted in by the push adding it (the library's v0.51.1): the
        default-* kinds folded into the source-rules baseline froze their sites there, no separate file needed."""
        without = rows(drop=("limit\tdefault-",))
        start = self.commit({SOURCE_RULES: without}, "source rules before the default kinds")
        opted = rows("default-boolean\ta/src/main/scala/B.scala\t2", "default-collaborator\ta/src/main/scala/B.scala\t1")
        head = self.commit({SOURCE_RULES: opted}, "the default kinds folded in")
        self.assert_passes(opted, rng=f"{start}..{head}")

    def test_hand_json_added_or_raised_is_refused_whatever_the_trailer_a_fall_is_recorded(self):
        """The hand-json baseline (the owner, 2026-12-13) only falls: a new source's limit is 0, a frozen source never rises,
        and no trailer admits either -- the JSON is decoded into a case class instead."""
        added = rows("hand-json\ta/src/main/scala/B.scala\t1")
        head = self.commit({HAND_JSON: added}, "a hand-read field\n\nDesign: no trailer admits it")
        self.assert_fails(added, "B.scala", rng=f"{self.base}..{head}")
        raised = rows("hand-json\ta/src/main/scala/A.scala\t5", drop=("hand-json\ta/",))
        self.assert_fails(raised, "hand-json a/src/main/scala/A.scala: 5, past its baseline 4")
        fell = rows("hand-json\ta/src/main/scala/A.scala\t1", drop=("hand-json\ta/",))
        head = self.commit({HAND_JSON: fell}, "decode the film page into its wire class")
        self.assert_passes(fell, rng=f"{head}~1..{head}")

    def test_a_value_class_lambda_added_or_raised_is_refused_whatever_the_trailer_an_exception_row_keeps_one(self):
        """The value-class baseline (the owner, 2026-12-17: adopted, "start working on reducing it to zero not exempted") only
        falls: a source with a new lambda the compiler eta-reduces into a ClassCastException is refused whatever the trailer, a
        frozen source never rises, a fall is recorded, and only a dated row of scala-mixed-exceptions.tsv keeps one."""
        frozen, new = "a/src/test/scala/ASpec.scala", "a/src/main/scala/B.scala"
        added = rows(f"value-class-lambda\t{new}\t1")
        head = self.commit({VALUE_CLASS: added}, "an unwrapping lambda\n\nDesign: no trailer admits it")
        self.assert_fails(added, "B.scala", rng=f"{self.base}..{head}")
        self.commit({VALUE_CLASS: ROWS}, "back")
        self.assert_fails(rows(f"value-class-lambda\t{frozen}\t3", drop=(f"value-class-lambda\t{frozen}",)),
                          f"value-class-lambda {frozen}: 3, past its baseline 2")
        self.assert_only_unrecorded(rows(f"value-class-lambda\t{frozen}\t1", drop=(f"value-class-lambda\t{frozen}",)),
                                    f"value-class-lambda {frozen} 2 -> 1")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": f"value-class-lambda\t{new}\t2026-12-17\twhy\t1\n"}, "keep one")
        self.assert_passes(added)

    def test_an_opt_in_kind_added_or_raised_is_refused_whatever_the_trailer_an_exception_row_keeps_one(self):
        """Every opt-in kind's baseline (scripts/ratchets_lib/opt_in_kinds.py) only falls: a source with a new instance is refused
        whatever the trailer, a frozen source never rises, a fall is recorded, and only a dated row of
        scala-mixed-exceptions.tsv keeps one."""
        frozen, new = "a/src/main/scala/A.scala", "a/src/test/scala/BSpec.scala"
        for entry in opt_in_kinds.OPT_INS:
            for kind in entry.kinds:
                with self.subTest(kind=kind):
                    added = rows(f"{kind}\t{new}\t1")
                    start = self.commit({entry.baseline: ROWS, "test/resources/scala-mixed-exceptions.tsv": ""}, f"{kind} start")
                    head = self.commit({entry.baseline: added}, f"a new {kind}\n\nDesign: no trailer admits it")
                    self.assert_fails(added, "BSpec.scala", rng=f"{start}..{head}")
                    self.commit({entry.baseline: ROWS}, f"{kind} back")
                    self.assert_fails(rows(f"{kind}\t{frozen}\t3", drop=(f"{kind}\t{frozen}",)),
                                      f"{kind} {frozen}: 3, past its baseline 2")
                    self.assert_only_unrecorded(rows(f"{kind}\t{frozen}\t1", drop=(f"{kind}\t{frozen}",)),
                                                f"{kind} {frozen} 2 -> 1")
                    self.commit({"test/resources/scala-mixed-exceptions.tsv": f"{kind}\t{new}\t2027-01-02\twhy\t1\n"}, f"keep one {kind}")
                    self.assert_passes(added)

    def test_a_misplaced_marker_is_refused_outright_a_test_without_a_marker_is_no_finding(self):
        """The point markers (the owner, 2026-12-17): a marker is optional, so the baseline holds no unmarked-tests kind and a new
        test source carries no row; a misplaced marker is refused outright and no dated scala-mixed-exceptions.tsv row keeps one."""
        frozen = "a/src/test/scala/ASpec.scala"
        self.assert_passes(ROWS)
        misplaced = rows(f"point-marker\t{frozen}\t1")
        self.assert_fails(misplaced, f"point-marker {frozen}: 1, past the limit 0")
        self.commit({"test/resources/scala-mixed-exceptions.tsv": f"point-marker\t{frozen}\t2026-12-17\twhy\t1\n"}, "keep")
        self.assert_fails(misplaced, "point-marker")

    def test_the_json_ld_flattening_the_exceptions_hold_is_theirs_any_other_source_still_refused(self):
        """THE ONE HAND-JSON EXCEPTION (the owner, 2026-12-14): a `hand-json` key the exceptions table holds is left to it
        (mixed_exceptions.py holds it to its limit), so it passes with no baseline row; a source without a row is still a
        new hand-json source, refused."""
        flattening = "common/src/main/scala/tools/JsonLdNodes.scala"
        table = f"hand-json\t{flattening}\t2026-12-14\twhy\t5\n"
        self.commit({"test/resources/scala-mixed-exceptions.tsv": table}, "keep the JSON-LD flattening")
        self.assert_passes(rows(f"hand-json\t{flattening}\t5"))
        self.assert_fails(rows(f"hand-json\t{flattening}\t5", "hand-json\ta/src/main/scala/B.scala\t1"), "B.scala")

    def test_no_trailer_admits_a_new_or_risen_complexity_length_or_duplication_row(self):
        """THE NEW-CODE RULE (the owner, 2026-12-16: "fix all or exempt with reason"): the trailer that used to admit a row
        (`Complexity:`, `Length:`, `Duplication:`) admits none -- a new method over a limit, a frozen row rising, a new clone group."""
        for path, grown, trailer, said in (
                (COMPLEXITY, rows("cognitive\ta/src/main/scala/C.scala:C.h\t16"), "Complexity", "cognitive a/src/main/scala/C.scala:C.h raised <=15 -> 16"),
                (COMPLEXITY, rows("cognitive\ta/src/main/scala/A.scala:A.f\t22", drop=("cognitive\ta/",)), "Complexity",
                 "cognitive a/src/main/scala/A.scala:A.f raised 20 -> 22"),
                (LENGTH, rows("file-lines\ta/src/main/scala/C.scala\t801"), "Length", "file-lines a/src/main/scala/C.scala raised <=800 -> 801"),
                (DUPLICATION, rows("copies\ta/src/main/scala/C.scala|a/src/main/scala/D.scala\t2"), "Duplication", "copies a/src/main/scala/C.scala|a/src/main/scala/D.scala raised")):
            with self.subTest(path=path, said=said):
                before = self.commit({"README": said}, "before")
                head = self.commit({path: grown}, f"a rise\n\n{trailer}: the parser's one state machine\nCo-Authored-By: A <a@b.c>")
                self.assert_fails(grown, "no trailer admits a rise", said, rng=f"{before}..{head}")
                self.commit({path: ROWS}, "back")

    def test_update_refuses_to_record_a_rise(self):
        rc, out = self.run_tool("update", rows("cognitive\ta/src/main/scala/C.scala:C.h\t16"))
        self.assertEqual(1, rc, out)
        self.assertIn("refusing to record a rise", out)
        self.assertIn("a dated row of its exception table", out)
        with open(os.path.join(self.repo, COMPLEXITY)) as f:
            self.assertNotIn("C.scala:C.h", f.read())

    def test_a_quality_exception_row_holds_a_new_method_to_its_limit(self):
        """A method kept on purpose is a dated row of quality-exceptions.tsv (its date, why and trailer are
        quality_exception_rows.py's): its key leaves the baseline's rows, `update` writes none, and the ratchet holds it to
        the row's limit -- a rise refused, a fall refused until the limit is lowered, a method within the limit striking it.
        Another language's row is not this ratchet's to judge."""
        table = ("cognitive\ta/src/main/scala/C.scala:C.h\t2026-12-16\tstate machine: the parser's one table of states\t16\n"
                 "cognitive\tscripts/x.py:f\t2026-12-16\tstate machine: a Python tool's own table of states\t30\n")
        self.commit({QUALITY_EXCEPTIONS: table}, "keep one")
        self.assert_passes(rows("cognitive\ta/src/main/scala/C.scala:C.h\t16"))
        rc, out = self.run_tool("update", rows("cognitive\ta/src/main/scala/C.scala:C.h\t16"), "--ratchet", "complexity")
        self.assertEqual(0, rc, out)
        with open(os.path.join(self.repo, COMPLEXITY)) as f:
            self.assertNotIn("C.scala:C.h", f.read())
        self.assert_fails(rows("cognitive\ta/src/main/scala/C.scala:C.h\t17"), "EXCEPTION ROWS", "past its exemption's limit 16")
        self.assert_fails(rows("cognitive\ta/src/main/scala/C.scala:C.h\t15"), "below its exemption's limit 16")
        self.assert_fails(rows(), "cognitive a/src/main/scala/C.scala:C.h: within its rule now")

    def test_another_ratchets_trailer_does_not_count(self):
        grown = rows("cognitive\ta/src/main/scala/A.scala:A.f\t22", drop=("cognitive\ta/",))
        head = self.commit({COMPLEXITY: grown}, "a hairy method\n\nCoupling: not this one")
        self.assert_fails(grown, "cognitive a/src/main/scala/A.scala:A.f raised 20 -> 22", rng=f"{self.base}..{head}")

    def test_a_trailer_on_a_commit_not_changing_the_baseline_does_not_count(self):
        grown = rows("cognitive\ta/src/main/scala/C.scala:C.h\t16")
        self.commit({COMPLEXITY: grown}, "a hairy method")
        head = self.commit({"README": "x\n"}, "docs\n\nComplexity: not this commit's")
        self.assert_fails(grown, "C.scala:C.h raised", rng=f"{self.base}..{head}")

    # ── a batch push: each rise justified on the commit making it (trailers.py, THE ATTRIBUTION RULE) ──

    def test_an_empty_trailer_does_not_count(self):
        grown = rows("cognitive\ta/src/main/scala/C.scala:C.h\t16")
        head = self.commit({COMPLEXITY: grown}, "a hairy method\n\nComplexity: ")
        self.assert_fails(grown, "C.scala:C.h raised", rng=f"{self.base}..{head}")

    def test_a_raised_limit_is_growth(self):
        grown = rows("limit\tcognitive\t25", drop=("limit\tcognitive",))
        head = self.commit({COMPLEXITY: grown}, "looser")
        self.assert_fails(grown, "limit cognitive raised 15 -> 25", rng=f"{self.base}..{head}")

    def test_a_tightened_limit_freezing_what_is_past_it_needs_no_trailer(self):
        # the limit lowered 15 -> 10 and every method between them frozen (scripts/quality-report --update): no rise
        tightened = rows("limit\tcognitive\t10", "cognitive\ta/src/main/scala/C.scala:C.h\t13", drop=("limit\tcognitive",))
        head = self.commit({COMPLEXITY: tightened}, "tighter")
        self.assert_passes(tightened, rng=f"{self.base}..{head}")

    def test_a_new_method_past_a_tightened_limit_fails_and_its_row_is_growth(self):
        tightened = rows("limit\tcognitive\t10", drop=("limit\tcognitive",))
        tighter = self.commit({COMPLEXITY: tightened}, "tighter")
        grown = tightened + "cognitive\ta/src/main/scala/D.scala:D.k\t11\n"
        self.assert_fails(grown, "cognitive a/src/main/scala/D.scala:D.k: 11, past the limit 10 (no baseline row)")
        head = self.commit({COMPLEXITY: grown}, "a method under the old limit")
        self.assert_fails(grown, "cognitive a/src/main/scala/D.scala:D.k raised <=10 -> 11", rng=f"{tighter}..{head}")

    def test_a_measure_counting_only_longer_clones_fails(self):
        self.assert_fails(rows("limit\tclone-tokens\t100", drop=("limit\tclone-tokens",)), "DUPLICATION GREW",
                          "the measure's clone-tokens limit 100 is past the baseline's 50")

    def test_a_raised_clone_token_limit_is_growth(self):
        grown = rows("limit\tclone-tokens\t100", drop=("limit\tclone-tokens",))
        head = self.commit({DUPLICATION: grown}, "count only longer clones")
        self.assert_fails(grown, "limit clone-tokens raised 50 -> 100", rng=f"{self.base}..{head}")

    def test_a_shrunk_baseline_needs_no_trailer(self):
        shrunk = rows(drop=("inner-defs",))
        head = self.commit({COMPLEXITY: shrunk}, "split B.g")
        self.assert_passes(shrunk, rng=f"{self.base}..{head}")

    # ── update, and malformed input ──

    def test_a_malformed_row_is_an_error_not_a_pass(self):
        rc, out = self.check(ROWS + "cognitive\tx\n")
        self.assertEqual(2, rc, out)

    def test_a_measure_without_a_limit_row_is_an_error_not_a_pass(self):
        rc, out = self.check(rows(drop=("limit\tcyclomatic",)))
        self.assertEqual(2, rc, out)


if __name__ == "__main__":
    unittest.main()
