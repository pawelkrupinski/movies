#!/usr/bin/env python3
"""The pure decisions that batch 29 of the `mixed` split took out of functions that also did IO: scalafix-organize's
`--check` report, the landing check's drift and spec-group lines, the iOS floors read from a file's text, the credential
loader's answer, mongosh's user record, the what-if verdict record's newest lines, the touched-method spans and the
dead-code ranking from the sources' texts.

    python3 scripts/mixed_py_29_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import dead_code  # noqa: E402
import identity_landing_check_verdict as verdict  # noqa: E402
import identity_stamp_carry_published as published  # noqa: E402
import ios_compile_check  # noqa: E402
import ios_release  # noqa: E402
import mongo_grants  # noqa: E402
import scalafix_organize  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import touched_methods  # noqa: E402


def say_why(log: str) -> str:
    return f": why of {log}"


class ScalafixCheckReportTest(unittest.TestCase):
    def test_nothing_changed_says_the_imports_are_in_order(self) -> None:
        self.assertEqual((["scalafix-organize: every source's imports are in order (7 s)"], 0),
                         scalafix_organize.check_report([], 7))

    def test_changed_sources_are_listed_and_counted_and_exit_1(self) -> None:
        self.assertEqual((["a.scala\nb.scala", "scalafix-organize: 2 source(s) would change (7 s)"], 1),
                         scalafix_organize.check_report(["a.scala", "b.scala"], 7))


class LandingCheckReportTest(unittest.TestCase):
    def test_a_passed_group_owes_nothing_and_never_asks_why(self) -> None:
        def never(log: str) -> str:
            raise AssertionError(log)

        self.assertEqual(verdict.Report("  identity    passed", [], []),
                         verdict.group_report("identity", "passed", "/out/identity", [], never))

    def test_a_group_that_could_not_run_is_unknown_and_says_why_from_its_ci_run_log(self) -> None:
        self.assertEqual(verdict.Report("  identity    could not run: why of /out/identity/ci-run.log (/out/identity/)", [],
                                        ["identity"]),
                         verdict.group_report("identity", "could-not-run", "/out/identity", [], say_why))

    def test_a_failed_group_blocks_with_a_row_a_failure_and_names_its_log(self) -> None:
        report = verdict.group_report("page", "failed", "/out/page", ["Spec\ttest\tdetail"], say_why)
        self.assertEqual("  page        FAILED (/out/page/sbt.log)", report.line)
        self.assertEqual(["Spec\ttest\t" + verdict.sbt.hint("Spec", "test", "detail")], report.blocked)
        self.assertEqual([], report.unknown)

    def test_a_failed_group_with_no_failure_named_blocks_with_one_row_for_the_group(self) -> None:
        report = verdict.group_report("page", "failed", "/out/page", [], say_why)
        self.assertEqual(["page\t(sbt failed, no test named)\t" + verdict.sbt.hint("page", "(sbt failed, no test named)")],
                         report.blocked)

    def test_drift_green_says_its_last_line_and_owes_nothing(self) -> None:
        self.assertEqual(verdict.Report("  drift       no flips", [], []), verdict.drift_report(0, "no flips", "/out", say_why))

    def test_drift_red_blocks_with_its_hint(self) -> None:
        report = verdict.drift_report(1, "2 flips", "/out", say_why)
        self.assertEqual(("  drift       2 flips", []), (report.line, report.unknown))
        self.assertEqual(["drift\t2 flips\t" + verdict.DRIFT_HINT.format(out="/out")], report.blocked)

    def test_drift_that_could_not_check_is_unknown_and_says_why_from_its_log(self) -> None:
        self.assertEqual(verdict.Report("  drift       could not check: why of /out/drift.log (/out/drift.log)", [], ["drift"]),
                         verdict.drift_report(2, "", "/out", say_why))


class IosFloorTextTest(unittest.TestCase):
    def test_each_matching_line_gives_its_value_and_the_rest_none(self) -> None:
        text = "x\n\t\tIPHONEOS_DEPLOYMENT_TARGET = 17.0;\nIPHONEOS_DEPLOYMENT_TARGET = 18.1;\n"
        self.assertEqual(["17.0", "18.1"], ios_compile_check.matched_values(
            text, r".*IPHONEOS_DEPLOYMENT_TARGET = ([0-9.]+);", lambda m: m.group(1)))

    def test_a_text_with_no_match_gives_none(self) -> None:
        self.assertEqual([], ios_compile_check.matched_values("nothing", r"x(\d)", lambda m: m.group(1)))


class CredentialLinesTest(unittest.TestCase):
    def test_three_lines_from_a_loader_that_succeeded_are_taken(self) -> None:
        self.assertEqual(["key", "issuer", "/keys", ""], ios_release.credential_lines(0, "key\nissuer\n/keys\n"))

    def test_a_failed_loader_exits_with_its_status_and_a_short_answer_with_1(self) -> None:
        with self.assertRaises(SystemExit) as failed:
            ios_release.credential_lines(7, "key\nissuer\n/keys\n")
        self.assertEqual(7, failed.exception.code)
        with self.assertRaises(SystemExit) as short:
            ios_release.credential_lines(0, "key\n")
        self.assertEqual(1, short.exception.code)


class MongoUserRecordTest(unittest.TestCase):
    def test_a_printed_record_gives_its_roles(self) -> None:
        out = 'warning noise\n{"user":"app","roles":[{"role":"read","db":"kinowo"}]}'
        self.assertEqual([{"role": "read", "db": "kinowo"}], mongo_grants.roles_in(out))

    def test_nothing_printed_is_no_such_user(self) -> None:
        self.assertIsNone(mongo_grants.roles_in(""))

    def test_a_null_record_is_no_such_user_and_a_record_without_roles_holds_none(self) -> None:
        self.assertIsNone(mongo_grants.roles_in("null"))
        self.assertEqual([], mongo_grants.roles_in('{"user":"app"}'))


class WhatIfRecordTest(unittest.TestCase):
    def test_a_later_line_of_a_country_wins_and_a_blank_country_is_dropped(self) -> None:
        text = "pl\tdone\told\n\tdone\tx\nde\tdone\tone\npl\tdone\tnew\n"
        self.assertEqual({"pl": ["pl", "done", "new"], "de": ["de", "done", "one"]}, published.newest_by_country(text))

    def test_no_text_is_no_country(self) -> None:
        self.assertEqual({}, published.newest_by_country(""))


class SpansTest(unittest.TestCase):
    def test_rows_become_spans_and_a_blank_row_is_none(self) -> None:
        self.assertEqual([("a.scala", "a.scala:A.f", 3, 9)],
                         touched_methods.spans_of(["a.scala\ta.scala:A.f\t3\t9\n", "\n", "  \n"]))


class DeadCodeRankingTest(unittest.TestCase):
    def test_rows_are_sized_from_their_sources_and_ranked_unreferenced_classes_largest_first(self) -> None:
        small = {"source": "s.scala", "name": "tools.Small", "kind": "class", "verdict": "unreferenced"}
        big = {"source": "b.scala", "name": "tools.Big", "kind": "class", "verdict": "unreferenced"}
        used = {"source": "b.scala", "name": "tools.Big.twice", "kind": "method", "verdict": "test-only"}
        texts = {"s.scala": "class Small\n", "b.scala": "class Big {\n  def twice = 2\n}\n"}
        ranked = dead_code.ranked_by_size([used, small, big], texts)
        self.assertEqual(["tools.Big", "tools.Small", "tools.Big.twice"], [r["name"] for r in ranked])
        self.assertEqual(3, big["lines"])

    def test_a_source_that_cannot_be_read_is_empty(self) -> None:
        self.assertEqual("", dead_code.source_text(Files.in_memory(), "/no/such/source.scala"))


if __name__ == "__main__":
    unittest.main()
