#!/usr/bin/env python3
"""precheck_scripttests: which self-tests the precheck runs -- all of a script change within the cap, else the budgeted
share, the change's own tests first, then the quickest."""
from __future__ import annotations

import os
import sys
import unittest

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook import precheck_scripttests as p  # noqa: E402

LIMITS = p.Limits(cap=3, budget=10)


def listing(*tests: str) -> str:
    return "".join(f"{t}\t-\t\n" for t in tests)


class ScriptTestPlanTest(unittest.TestCase):
    def test_a_script_change_within_the_cap_runs_every_selected_test_naming_none(self) -> None:
        plan = p.script_test_plan(0, listing("scripts/a-test.sh", "scripts/b_test.py"), "scripts/a.sh\n", "", LIMITS)
        self.assertEqual(p.ScriptTestPlan(p.Runs.ALL), plan)

    def test_a_list_that_failed_runs_all_under_a_script_root_and_nothing_elsewhere(self) -> None:
        self.assertEqual(p.Runs.ALL, p.script_test_plan(1, "", "scripts/a.sh\n", "", LIMITS).runs)
        self.assertEqual(p.Runs.NONE, p.script_test_plan(1, "", "worker/A.scala\n", "", LIMITS).runs)

    def test_nothing_selected_runs_nothing(self) -> None:
        self.assertEqual(p.ScriptTestPlan(p.Runs.NONE), p.script_test_plan(0, "", "scripts/a.sh\n", "", LIMITS))

    def test_a_wide_selection_runs_its_own_tests_first_then_the_quickest_within_the_budget(self) -> None:
        tests = [f"scripts/t{i}_test.py" for i in range(1, 6)] + ["scripts/ci/own-test.sh"]
        durations = "scripts/t1_test.py\t9\nscripts/t2_test.py\t1\nscripts/t3_test.py\t11\nscripts/t4_test.py\t2\n" \
                    "scripts/t5_test.py\t4\nscripts/ci/own-test.sh\t8\n"
        plan = p.script_test_plan(0, listing(*tests), "scripts/ci/own.sh\n", durations, LIMITS)
        self.assertEqual(p.Runs.SOME, plan.runs)
        # 8 slots: each ends within 10 s; t3 (11 s) alone is past the budget
        self.assertEqual(("scripts/ci/own-test.sh", "scripts/t2_test.py", "scripts/t4_test.py", "scripts/t5_test.py",
                          "scripts/t1_test.py"), plan.tests)
        self.assertEqual("5 of 6 selected self-tests ran within the 10 s budget (own first, then the quickest), "
                         "1 left to the landing check", plan.note)

    def test_a_change_under_no_script_root_is_budgeted_whatever_its_count(self) -> None:
        # a spec change selecting lint-registry-test.sh by its declared reads (4 landing reds, 2026-12-05..12)
        plan = p.script_test_plan(0, listing("scripts/hooks/lint-registry-test.sh"), "web/src/test/scala/XSpec.scala\n",
                                  "scripts/hooks/lint-registry-test.sh\t17\n", p.Limits(cap=30, budget=30))
        self.assertEqual((p.Runs.SOME, ("scripts/hooks/lint-registry-test.sh",)), (plan.runs, plan.tests))

    def test_slots_fill_in_turn_so_a_second_round_must_end_within_the_budget_too(self) -> None:
        tests = [f"scripts/t{i}_test.py" for i in range(10)]
        self.assertEqual(tests[:8], p.fitting(tests, [6.0] * 10, 10))
        self.assertEqual(tests, p.fitting(tests, [5.0] * 10, 10))

    def test_a_test_with_no_recorded_pass_counts_as_unknown_seconds(self) -> None:
        plan = p.script_test_plan(0, listing("scripts/new_test.py"), "web/x.scala\n", "", p.Limits(cap=3, budget=19))
        self.assertEqual(p.Runs.NONE, plan.runs)
        self.assertIn("0 of 1 selected", plan.note)

    def test_the_durations_cache_is_run_script_tests_own(self) -> None:
        self.assertEqual("/h/.cache/kinowo-script-tests/durations.tsv", p.durations_path({"HOME": "/h"}))
        self.assertEqual("/x.tsv", p.durations_path({"HOME": "/h", "RUN_SCRIPT_TESTS_DURATIONS": "/x.tsv"}))


if __name__ == "__main__":
    unittest.main()
