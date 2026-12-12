#!/usr/bin/env python3
"""precheck_refusals.py: a refused step's lines name the failing entries first -- ratchet kind and key, spec, test, self-test
file -- and the hook's chatter and the passing rows never come first (the real logs of 2026-12-03 and 2026-12-09)."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook import precheck_refusals as r  # noqa: E402

CYAN, YELLOW, OFF = "\x1b[36m", "\x1b[33m", "\x1b[0m"
RATCHET_LOG = f"""    WARN frozen-rows: 2 frozen ratchet row(s) in 1 file(s) this push touches did not fall
    {CYAN}▸ pre-push{OFF} --checks-only: the red gate is not judged
    coupling: within test/resources/coupling-baseline.tsv (237 rows)
    coupling exemptions: 31 rows, each with its date and a specific why
    COMPLEXITY GREW past test/resources/complexity-baseline.tsv:
      - cyclomatic scrapers/A.scala:A.run: 11, past the limit 10 (no baseline row)
      - cognitive scrapers/B.scala:B.go: 12, past the limit 10 (no baseline row)
      Split the method, or record it.
    duplication: within test/resources/duplication-baseline.tsv (1 rows past a limit)
    MIXED FELL BELOW test/resources/scala-mixed-baseline.tsv, UNRECORDED (2 rows): lock the fall in
      - mixed worker/C.scala:C.wanted 4 -> within the limit
    {YELLOW}! pre-push{OFF} sbt FAILED (19s)
    {YELLOW}! pre-push{OFF} blocked by: sbt (21s). Fix, or bypass with PREPUSH_SKIP="sbt" / --no-verify.
"""


class UnregisteredSpecTest(unittest.TestCase):
    def test_each_rowless_spec_is_a_scalatest_failure_line_agentctl_names_a_test_by(self) -> None:
        lines = r.unregistered_detail("scrapers:clients.amondo.AmondoClientSpec\nworker:deploy.XSpec\n").splitlines()
        self.assertEqual(2, len(lines))
        self.assertRegex(lines[0], r"^- scrapers:clients\.amondo\.AmondoClientSpec has no lint-registry row.* \*\*\* FAILED \*\*\*$")
        self.assertEqual("", r.unregistered_detail(""))

    def test_the_registry_step_verdict(self) -> None:
        self.assertEqual(("PASS", ""), r.registry_verdict(0, ""))
        self.assertEqual("FAIL", r.registry_verdict(0, "a:B\n")[0])
        self.assertEqual(("UNCHECKED", ""), r.registry_verdict(1, "a:B\n"))

    def test_only_a_spec_or_the_registry_selects_the_check(self) -> None:
        self.assertTrue(r.touches_specs_or_registry("a\nscrapers/src/test/scala/clients/XSpec.scala\n"))
        self.assertTrue(r.touches_specs_or_registry("scripts/hooks/lint-registry.tsv\n"))
        self.assertFalse(r.touches_specs_or_registry("worker/src/main/scala/A.scala\nscripts/x.py\n"))


class RefusalDetailTest(unittest.TestCase):
    def test_a_ratchet_refusal_names_each_entry_with_its_kind_and_key_before_anything_else(self) -> None:
        lines = r.refusal_detail(RATCHET_LOG).splitlines()
        self.assertEqual([
            "failed checks: sbt",
            "COMPLEXITY GREW past test/resources/complexity-baseline.tsv: cyclomatic scrapers/A.scala:A.run: 11, "
            "past the limit 10 (no baseline row)",
            "COMPLEXITY GREW past test/resources/complexity-baseline.tsv: cognitive scrapers/B.scala:B.go: 12, "
            "past the limit 10 (no baseline row)",
            "MIXED FELL BELOW test/resources/scala-mixed-baseline.tsv, UNRECORDED (2 rows): lock the fall in: "
            "mixed worker/C.scala:C.wanted 4 -> within the limit"], lines)

    def test_an_exceptions_table_refusal_whose_reason_reads_like_a_passing_row_is_kept(self) -> None:
        log = ("! pre-push sbt FAILED (19s)\n"
               "THE SCALA EXCEPTIONS of test/resources/scala-mixed-exceptions.tsv do not hold:\n"
               "  - parameters web/src/main/scala/controllers/DebugCountries.scala:DebugStack.this: within its rule now "
               "(or gone): strike its exemption\n")
        self.assertEqual(["failed checks: sbt",
                          "THE SCALA EXCEPTIONS of test/resources/scala-mixed-exceptions.tsv do not hold: parameters "
                          "web/src/main/scala/controllers/DebugCountries.scala:DebugStack.this: within its rule now "
                          "(or gone): strike its exemption"], r.refusal_detail(log).splitlines())

    def test_when_nothing_survives_the_filter_the_last_lines_are_the_reason(self) -> None:
        log = "x: within a\nsomething: within b\n\nthird: within c\nfourth: within d\n"
        self.assertEqual("something: within b\nthird: within c\nfourth: within d\n", r.refusal_detail(log))

    def test_the_checks_that_failed_are_named_first_once_each_in_order(self) -> None:
        log = ("! pre-push designrules FAILED (2s)\nCOMPLEXITY GREW past x:\n  - a 1\n"
               "\x1b[33m! pre-push\x1b[0m catalogue FAILED (1s)\n! pre-push designrules FAILED (3s)\n")
        self.assertEqual("failed checks: designrules, catalogue", r.refusal_detail(log).splitlines()[0])

    def test_a_heading_with_no_entries_stays_as_the_line(self) -> None:
        self.assertEqual("PYTHON QUALITY PAST A LIMIT where no row is admitted\n",
                         r.refusal_detail("PYTHON QUALITY PAST A LIMIT where no row is admitted:\nsomething else\n"))

    def test_entries_are_capped_a_heading(self) -> None:
        log = "DUPLICATION GREW past x:\n" + "".join(f"  - copy {i}\n" for i in range(20))
        self.assertEqual(r.HEADING_ITEMS, len(r.refusal_detail(log).splitlines()))

    def test_sbt_failures_name_the_specs_first_then_the_tests_with_their_message(self) -> None:
        log = ("[info] ASpec:\n[info] - should pass\n[info] - should fail *** FAILED ***\n[info]   1 did not equal 2\n"
               "[info]   at A.scala:3\n[error] Failed tests:\n[error] \tdeploy.ASpec\n[error] \tdeploy.BSpec\n"
               "[error] (worker / Test / testOnly) sbt.TestsFailedException\n")
        lines = r.refusal_detail(log).splitlines()
        self.assertEqual("failing specs: deploy.ASpec, deploy.BSpec", lines[0])
        self.assertEqual(["[info] - should fail *** FAILED ***", "[info]   1 did not equal 2"], lines[1:3])
        self.assertNotIn("[info] - should pass", lines)

    def test_a_log_naming_nothing_keeps_its_lines_less_the_chatter(self) -> None:
        log = f"{CYAN}▸ pre-push{OFF} the red gate\ndriftguards: abc123: Drift-Slice missing\n"
        self.assertEqual("driftguards: abc123: Drift-Slice missing\n", r.refusal_detail(log))

    def test_script_test_rows_come_first(self) -> None:
        text = "running 3\nPASS      1s  scripts/a-test.sh\nFAIL      3s  scripts/x-test.sh\nPOLLUTE  5s  scripts/y_test.py\n── FAIL x\n"
        lines = r.script_test_detail("FAIL", text).splitlines()
        self.assertEqual(["FAIL      3s  scripts/x-test.sh", "POLLUTE  5s  scripts/y_test.py"], lines[:2])


    def test_a_run_not_failed_keeps_its_text_whole(self) -> None:
        self.assertEqual("PASS 1s x\n", r.script_test_detail("UNCHECKED", "PASS 1s x\n"))

    def test_a_wide_selection_says_how_many_and_a_failed_list_or_a_narrow_one_says_nothing(self) -> None:
        listing = "".join(f"scripts/t{i}-test.sh\t-\t\n" for i in range(31))
        self.assertEqual("31 self-tests selected, past 30: left to the landing check", r.wide_selection(0, listing, 30))
        self.assertEqual("", r.wide_selection(0, listing, 31))
        self.assertEqual("", r.wide_selection(1, listing, 30))


class ScriptRootsTest(unittest.TestCase):
    def test_a_path_under_a_script_root_is_a_script_change(self) -> None:
        for path in ("scripts/x.py", ".github/scripts/a.py", ".github/actions/a/action.yml", "android/scripts/b.sh",
                     "ios/scripts/c.sh"):
            self.assertTrue(r.touches_script_roots(f"worker/A.scala\n{path}\n"), path)

    def test_other_paths_are_not(self) -> None:
        self.assertFalse(r.touches_script_roots("worker/src/main/scala/A.scala\ndocs/x.md\n.github/workflows/ci.yml\n"))
        self.assertFalse(r.touches_script_roots(""))


if __name__ == "__main__":
    unittest.main()
