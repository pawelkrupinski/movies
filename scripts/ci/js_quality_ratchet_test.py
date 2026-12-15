#!/usr/bin/env python3
"""js_quality_ratchet.py: a production row past its baseline row fails, and so does a row-less production key past its
kind's limit (a NEW function, file, clone set or cycle over a limit) and a measure whose limit rose past the baseline's;
a row of a test, a page test or a script (outside ratchet-areas.tsv's paths) is never held; a fall passes, is said, and
`update` records it (tests' rows left out); a baseline grown in a range passes only when the commit changing it carries
the kind's trailer (`Complexity:`, `Length:`, `Duplication:`, `Coupling:`) in its final trailer block.
JS_QUALITY_RATCHET_UNDER_TEST names another copy of the tool (js-quality-ratchet-mutation-test.sh's mutants)."""

from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import ScratchRepositoryCase, scratch_git  # noqa: E402
TOOL = os.environ.get("JS_QUALITY_RATCHET_UNDER_TEST") or os.path.join(HERE, "js_quality_ratchet.py")
BASELINE = "test/resources/js-quality-baseline.tsv"
WEB = "web/src/main/assets/js"
DASH = "infra/version-dashboard/src"
AREAS = f"web-js\tglobals\t{WEB}\nversion-dashboard\timports\t{DASH}\n"

ROWS = f"""# a comment
limit\tcognitive\t10
limit\tcyclomatic\t10
limit\tinner-defs\t2
limit\tmethod-lines\t50
limit\tfile-lines\t500
limit\tcopies\t0
limit\tclone-tokens\t50
limit\tcycle\t0
limit\tfamily\t20
limit\tfamily-clones\t0
limit\tfamily-concepts\t0
limit\tfamily-bypass\t0
limit\tfamily-over-limit\t0
limit\tfamily-drift\t0
cognitive\t{WEB}/a.js:render\t15
method-lines\t{DASH}/server.ts:main\t81
file-lines\t{WEB}/a.js\t578
copies\t{WEB}/a.js\t2
cycle\t{WEB}/a.js|{WEB}/b.js\t2
"""
TEST_ROWS = ("method-lines\tpage-tests-playwright/tests/x.spec.ts:test.describe('x') callback\t300\n"
             "cognitive\tscripts/js-quality/report.js:overLimitRows\t30\n"
             "copies\tinfra/version-dashboard/test/a.test.ts\t4\n")


def rows(*extra: str, drop: tuple = ()) -> str:
    kept = [line for line in ROWS.splitlines() if not any(line.startswith(d) for d in drop)]
    return "\n".join(kept + list(extra)) + "\n"


class JsQualityRatchetTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.areas = os.path.join(self.dir.name, "ratchet-areas.tsv")
        with open(self.areas, "w") as f:
            f.write(AREAS)
        self.base = self.commit({BASELINE: ROWS}, "base")

    def run_tool(self, command, current, *extra):
        path = os.path.join(self.dir.name, "current.tsv")
        with open(path, "w") as f:
            f.write(current)
        done = self.run_python(TOOL, command, "--current", path, "--areas", self.areas, *extra)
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

    def baseline(self):
        with open(os.path.join(self.repo, BASELINE)) as f:
            return f.read()

    # ── the measured rows against the baseline ──

    def test_the_baseline_itself_passes(self):
        self.assertIn("js quality: within", self.assert_passes(ROWS))

    def test_a_new_function_over_a_limit_fails(self):
        self.assert_fails(rows(f"cyclomatic\t{WEB}/c.js:filter\t12"),
                          f"cyclomatic {WEB}/c.js:filter: 12, past the limit 10 (no baseline row)")

    def test_a_new_dashboard_function_over_a_limit_fails(self):
        self.assert_fails(rows(f"inner-defs\t{DASH}/mobile/view.ts:platformBlock\t3"),
                          f"inner-defs {DASH}/mobile/view.ts:platformBlock: 3, past the limit 2")

    def test_a_frozen_row_rising_fails(self):
        self.assert_fails(rows(f"cognitive\t{WEB}/a.js:render\t16", drop=("cognitive",)),
                          f"cognitive {WEB}/a.js:render: 16, past its baseline 15")

    def test_a_frozen_row_at_its_value_passes(self):
        self.assert_passes(rows())

    def test_a_new_file_clone_and_cycle_fail(self):
        self.assert_fails(rows(f"file-lines\t{WEB}/big.js\t501", f"copies\t{WEB}/a.js|{WEB}/c.js\t2",
                               f"cycle\t{WEB}/c.js|{WEB}/d.js\t2"),
                          f"file-lines {WEB}/big.js: 501", f"copies {WEB}/a.js|{WEB}/c.js: 2", f"cycle {WEB}/c.js|{WEB}/d.js: 2")

    def test_a_clone_set_gaining_a_copy_fails(self):
        self.assert_fails(rows(f"copies\t{WEB}/a.js\t3", drop=("copies",)), f"copies {WEB}/a.js: 3, past its baseline 2")

    def test_fan_out_and_distance_are_the_design_rules_not_this_ratchets(self):
        self.assert_passes(rows(f"fanout\t{WEB}/boot.js\t99", f"distance\t{DASH}\t0.9", "limit\tfanout\t9"))

    def test_a_measure_whose_limit_rose_fails(self):
        self.assert_fails(rows("limit\tclone-tokens\t60", drop=("limit\tclone-tokens",)),
                          "the measure's clone-tokens limit 60 is past the baseline's 50")

    def test_a_missing_limit_is_an_error(self):
        rc, out = self.check(rows(drop=("limit\tclone-tokens",)))
        self.assertEqual(2, rc, out)
        self.assertIn("no `limit<TAB>clone-tokens<TAB>N` row", out)

    def test_a_malformed_row_is_an_error(self):
        rc, out = self.check(rows("cognitive\tno value"))
        self.assertEqual(2, rc, out)

    # ── tests, page tests, Playwright and scripts are reported, never held ──

    def test_rows_of_tests_and_scripts_are_not_gated(self):
        out = self.assert_passes(rows(TEST_ROWS.rstrip("\n")))
        self.assertIn("5 production rows", out)

    def test_update_leaves_tests_and_scripts_out_of_the_baseline(self):
        rc, out = self.run_tool("update", rows(TEST_ROWS.rstrip("\n")))
        self.assertEqual(0, rc, out)
        self.assertNotIn("page-tests-playwright", self.baseline())
        self.assertNotIn("overLimitRows", self.baseline())
        self.assertNotIn("version-dashboard/test", self.baseline())

    # ── a moved source keeps its rows ──

    def move_a_js(self):
        """a.js added, then renamed to moved.js by git (content unchanged): the base the rename tests start from."""
        body = "".join(f"const line{i} = {i};\n" for i in range(40))
        self.commit({f"{WEB}/a.js": body}, "add a.js")
        scratch_git(self.repo, "mv", f"{WEB}/a.js", f"{WEB}/moved.js")
        scratch_git(self.repo, "commit", "-qm", "move a.js")

    def test_a_row_follows_its_file_renamed_at_the_same_value(self):
        self.move_a_js()
        self.assert_only_unrecorded(rows(f"cognitive\t{WEB}/moved.js:render\t15", drop=("cognitive",)))

    def test_a_renamed_files_row_rising_still_fails(self):
        self.move_a_js()
        self.assert_fails(rows(f"cognitive\t{WEB}/moved.js:render\t16", drop=("cognitive",)),
                          f"cognitive {WEB}/moved.js:render: 16, past the limit 10 (no baseline row)")

    def test_a_same_named_function_in_a_file_git_never_renamed_is_new(self):
        self.commit({f"{WEB}/other.js": "const x = 1;\n"}, "an unrelated file")
        self.assert_fails(rows(f"cognitive\t{WEB}/other.js:render\t15", drop=("cognitive",)),
                          f"cognitive {WEB}/other.js:render: 15, past the limit 10 (no baseline row)")

    def test_a_baseline_rekeyed_by_a_rename_needs_no_trailer(self):
        self.move_a_js()
        moved = rows(f"cognitive\t{WEB}/moved.js:render\t15", drop=("cognitive",))
        head = self.commit({BASELINE: moved}, "the baseline follows the rename")
        self.assert_passes(moved, rng=f"{self.base}..{head}")

    def test_a_baseline_row_raised_in_a_rename_needs_its_trailer(self):
        self.move_a_js()
        raised = rows(f"cognitive\t{WEB}/moved.js:render\t16", drop=("cognitive",))
        head = self.commit({BASELINE: raised}, "the baseline rises with the rename")
        self.assert_fails(raised, "THE JS/TS QUALITY BASELINE GREW", rng=f"{self.base}..{head}")

    # ── falls ──

    def test_an_unrecorded_fall_is_refused_and_update_records_it(self):
        """THE FALL LOCK (2026-11-28): a fall the baseline does not record is headroom to creep back -- refused until
        `update` records it, and then it passes."""
        fell = rows(f"cognitive\t{WEB}/a.js:render\t12", drop=("cognitive",))
        rc, out = self.check(fell)
        self.assertEqual(1, rc, out)
        self.assertIn("UNRECORDED (1 rows)", out)
        self.assertIn("run `scripts/js-quality-report --update`", out)
        self.assertIn(f"cognitive {WEB}/a.js:render 15 -> 12", out)
        rc, out = self.run_tool("update", fell)
        self.assertEqual(0, rc, out)
        written = self.baseline()
        self.assertTrue(written.startswith("# THE JS/TS QUALITY BASELINE"))
        self.assertIn(f"cognitive\t{WEB}/a.js:render\t12\n", written)
        self.assertNotIn("fanout", written)
        self.assertNotIn("distance", written)
        self.assertEqual(0, self.check(fell)[0])

    def test_a_shrunk_baseline_needs_no_trailer(self):
        fell = rows(drop=("cognitive",))
        head = self.commit({BASELINE: fell}, "render gets simpler")
        self.assert_passes(fell, rng=f"{self.base}..{head}")

    # ── a grown baseline and its trailer ──

    def test_a_grown_baseline_without_a_trailer_fails(self):
        grown = rows(f"cognitive\t{WEB}/c.js:filter\t12")
        head = self.commit({BASELINE: grown}, "a hairy filter")
        self.assert_fails(grown, "THE JS/TS QUALITY BASELINE GREW", "no `Complexity: <why>` trailer",
                          f"cognitive {WEB}/c.js:filter raised <=10 -> 12", rng=f"{self.base}..{head}")

    def test_a_trailer_admits_a_rise(self):
        grown = rows(f"cognitive\t{WEB}/c.js:filter\t12")
        head = self.commit({BASELINE: grown}, "a hairy filter\n\nComplexity: the URL grammar's one parser\n"
                                              "Co-Authored-By: A <a@b.c>")
        self.assert_passes(grown, rng=f"{self.base}..{head}")

    def test_a_family_rise_is_refused_whatever_trailer_the_commit_carries(self):
        """A family of implementations (scripts/lib/family_measure/families.py) only falls: no trailer admits a rise (2026-12-15)."""
        family = f"family\t{DASH}/port.ts:Fetch\t30\nfamily-clones\t{DASH}/port.ts:Fetch\t1"
        base = self.commit({BASELINE: rows(family)}, "a frozen family")
        self.assert_fails(rows(family.replace("Fetch\t30", "Fetch\t35")), f"family {DASH}/port.ts:Fetch: 35, past its baseline 30")
        grown = rows(family.replace("Fetch\t1", "Fetch\t2"))
        head = self.commit({BASELINE: grown}, "a second clone\n\nDesign: the two clients' one parser\n"
                                              "Duplication: the two clients' one parser\nCo-Authored-By: A <a@b.c>")
        self.assert_fails(grown, "no trailer admits a rise", f"family-clones {DASH}/port.ts:Fetch raised 1 -> 2",
                          rng=f"{base}..{head}")

    def test_every_family_is_frozen_not_only_those_past_the_limit(self):
        """A family within family-score is recorded too (2026-12-15): unrecorded is refused, a rise is refused, a new one past the
        limit is refused, and one gone is unrecorded until the baseline drops it."""
        small = f"family\t{DASH}/port.ts:Fetch\t12\nfamily-concepts\t{DASH}/port.ts:Fetch\t1"
        self.assert_fails(rows(small), f"family {DASH}/port.ts:Fetch new at 12", "UNRECORDED")
        self.commit({BASELINE: rows(small)}, "a small family")
        self.assert_passes(rows(small))
        self.assert_fails(rows(small.replace("Fetch\t12", "Fetch\t15")), f"family {DASH}/port.ts:Fetch: 15, past its baseline 12")
        self.assert_fails(rows(small, f"family\t{DASH}/other.ts:Sink\t21"),
                          f"family {DASH}/other.ts:Sink: 21, past the limit 20 (no baseline row)")
        self.assert_fails(rows(), f"family {DASH}/port.ts:Fetch 12 -> within the limit", "UNRECORDED")

    def test_each_kind_needs_its_own_trailer(self):
        grown = rows(f"cycle\t{WEB}/c.js|{WEB}/d.js\t2")
        head = self.commit({BASELINE: grown}, "a cycle\n\nComplexity: not the coupling one")
        self.assert_fails(grown, "no `Coupling: <why>` trailer", f"cycle {WEB}/c.js|{WEB}/d.js raised <=0 -> 2",
                          rng=f"{self.base}..{head}")
        head = self.commit({BASELINE: grown + "\n"}, "the cycle again\n\nCoupling: auth and overlays share one modal")
        self.assert_fails(grown, "no `Coupling: <why>` trailer", rng=f"{self.base}..{head}")  # the first commit's rise
        self.assert_passes(grown, rng=f"{head}~1..{head}")

    def test_a_trailer_outside_the_final_block_does_not_count(self):
        grown = rows(f"method-lines\t{WEB}/c.js:build\t60")
        head = self.commit({BASELINE: grown}, "a long builder\n\nLength: the panel's one template\n\n"
                                              "Co-Authored-By: A <a@b.c>")
        self.assert_fails(grown, "no `Length: <why>` trailer", "not in the final trailer block", rng=f"{self.base}..{head}")

    def test_a_raised_limit_is_growth(self):
        raised = rows("limit\tmethod-lines\t60", drop=("limit\tmethod-lines",))
        head = self.commit({BASELINE: raised}, "longer functions")
        self.assert_fails(raised, "limit method-lines raised 50 -> 60", rng=f"{self.base}..{head}")

    def test_a_grown_test_row_in_the_baseline_is_no_growth(self):
        grown = rows(TEST_ROWS.rstrip("\n"))
        head = self.commit({BASELINE: grown}, "a hand-added test row")
        self.assert_passes(grown, rng=f"{self.base}..{head}")


if __name__ == "__main__":
    unittest.main()
