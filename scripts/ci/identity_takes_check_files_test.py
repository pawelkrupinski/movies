#!/usr/bin/env python3
"""The identity takes check's files (its verdict and timings, the corpus-shape findings, the seeded checkouts, the
captures copied) over in-memory files (identity_takes_check_test.py runs the real tool over real directories)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import identity_takes_check as check_module  # noqa: E402
import identity_takes_check_context as ctx_module  # noqa: E402
import identity_takes_check_runs as runs  # noqa: E402
import identity_takes_check_sides as sides  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from vcs import tool_github  # noqa: E402

HEAD = "h" * 40
CHECKOUT = "/repo"


class Answering:
    """A runner whose every command succeeds, kept."""

    def __init__(self) -> None:
        self.commands: List[List[str]] = []

    def run(self, command: tool_process.Command) -> int:
        self.commands.append(list(command.argv))
        return 0

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.commands.append(list(command.argv))
        return tool_process.Captured(0, "", "")


def context(files: Files, runner: Answering) -> ctx_module.Context:
    env = {"GITHUB_STEP_SUMMARY": "/summary.md"}
    return ctx_module.Context(cc="pl", out="/out", here=CHECKOUT, head=HEAD, env=env, temp="/tmp/run", runner=runner,
                              gh=tool_github.GitHub(runner, env, files), git=tool_git.Git(runner, env, CHECKOUT), files=files,
                              clock=lambda: 100.0)


class Fixture(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.runner = Answering()
        self.ctx = context(self.files, self.runner)


class SpeakingTest(Fixture):
    def test_a_verdict_line_is_appended_to_the_verdict_and_to_the_step_summary_when_asked(self) -> None:
        self.ctx.verdict("one")
        self.ctx.verdict("two", summary=True)
        self.assertEqual("one\ntwo\n", self.files.read_text("/out/verdict.txt"))
        self.assertEqual("two\n", self.files.read_text("/summary.md"))

    def test_a_failure_replaces_the_verdict_by_why_there_is_none_and_ends_the_check_with_2(self) -> None:
        self.ctx.verdict("one")
        self.assertEqual(2, self.ctx.fail("no verdict").code)
        self.assertEqual("no verdict\n", self.files.read_text("/out/verdict.txt"))

    def test_a_phase_is_timed_from_the_last_restart_unless_its_seconds_are_given(self) -> None:
        self.ctx.mark = 90.0
        self.ctx.timing("base", "ran")
        self.ctx.timing("head", "reused", 0)
        self.assertEqual("base\t10\tran\nhead\t0\treused\n", self.files.read_text("/out/timings.tsv"))

    def test_a_file_is_nonempty_only_when_it_has_bytes(self) -> None:
        self.assertFalse(ctx_module.nonempty(self.files, "/out/x"))
        self.files.write_text("/out/x", "")
        self.assertFalse(ctx_module.nonempty(self.files, "/out/x"))
        self.files.write_text("/out/x", "y")
        self.assertTrue(ctx_module.nonempty(self.files, "/out/x"))


class FindingsTest(Fixture):
    def test_the_findings_of_a_country_are_its_recorded_shape_files_sorted_and_copied_into_the_out_directory(self) -> None:
        diagnostics = f"{CHECKOUT}/target/convergence-diagnostics"
        for name in ("corpus-shape-recorded-pl-b.txt", "corpus-shape-recorded-pl-a.txt", "corpus-shape-recorded-de-a.txt",
                     "corpus-shape-recorded-pl-a.log"):
            self.files.write_text(f"{diagnostics}/{name}", name)
        self.assertEqual([f"{diagnostics}/corpus-shape-recorded-pl-a.txt", f"{diagnostics}/corpus-shape-recorded-pl-b.txt"],
                         runs.findings(self.ctx, CHECKOUT))
        self.assertTrue(runs.shape_found(self.ctx, CHECKOUT, "/out/shape"))
        self.assertEqual(["corpus-shape-recorded-pl-a.txt", "corpus-shape-recorded-pl-b.txt"], self.files.list("/out/shape"))

    def test_a_checkout_with_no_diagnostics_has_no_findings(self) -> None:
        self.assertEqual([], runs.findings(self.ctx, CHECKOUT))
        self.assertFalse(runs.shape_found(self.ctx, CHECKOUT, "/out/shape"))
        self.assertTrue(self.files.is_dir("/out/shape"))


class CheckoutTest(Fixture):
    def test_a_checkout_is_seeded_with_the_compiled_classes_and_zinc_state_of_the_head_and_made_once(self) -> None:
        self.files.write_text(f"{CHECKOUT}/project/target/a.class", "a")
        self.files.write_text(f"{CHECKOUT}/worker/target/scala-3.9/classes/B.class", "b")
        self.files.write_text(f"{CHECKOUT}/worker/target/streams/log", "log")
        self.assertTrue(runs.checkout(self.ctx, "/wt/base", "b" * 40))
        self.assertEqual("a", self.files.read_text("/wt/base/project/target/a.class"))
        self.assertEqual("b", self.files.read_text("/wt/base/worker/target/scala-3.9/classes/B.class"))
        self.assertFalse(self.files.exists("/wt/base/worker/target/streams/log"))
        added = [c for c in self.runner.commands if "worktree" in c]
        self.assertEqual(1, len(added))
        self.files.make_directories("/wt/base")
        self.assertTrue(runs.checkout(self.ctx, "/wt/base", "b" * 40))
        self.assertEqual(added, [c for c in self.runner.commands if "worktree" in c])

    def test_the_heads_capture_is_copied_only_into_a_checkout_that_has_the_capture_directory(self) -> None:
        capture = f"{CHECKOUT}/test/resources/fixtures/identity-unmatched"
        for name in ("pl.json.gz", "pl.inputs", "readme.md"):
            self.files.write_text(f"{capture}/{name}", name)
        runs.copy_captures(self.ctx, "/wt/none")
        self.assertFalse(self.files.exists("/wt/none"))
        self.files.make_directories("/wt/one/test/resources/fixtures/identity-unmatched")
        runs.copy_captures(self.ctx, "/wt/one")
        self.assertEqual(["pl.inputs", "pl.json.gz"], self.files.list("/wt/one/test/resources/fixtures/identity-unmatched"))

    def test_a_copy_of_a_missing_file_fails_quietly_and_the_destination_is_made(self) -> None:
        self.assertFalse(runs.copy(self.ctx, "/none", "/out/x"))
        self.files.write_text("/src", "s")
        self.assertTrue(runs.copy(self.ctx, "/src", "/out/deep/x"))
        self.assertEqual("s", self.files.read_text("/out/deep/x"))


class ListingTest(unittest.TestCase):
    def test_a_directory_is_listed_sorted_and_a_missing_one_lists_nothing(self) -> None:
        files = Files.in_memory()
        files.write_text("/d/b", "")
        files.write_text("/d/a", "")
        self.assertEqual(["a", "b"], sides.listing(files, "/d"))
        self.assertEqual([], sides.listing(files, "/none"))


class UnchangedTest(unittest.TestCase):
    def test_nothing_moved_only_when_neither_takes_nor_shape_move_and_it_is_no_aa_self_test(self) -> None:
        self.assertTrue(check_module.unchanged(False, False, False))
        self.assertFalse(check_module.unchanged(False, True, False))
        self.assertFalse(check_module.unchanged(False, False, True))
        self.assertFalse(check_module.unchanged(True, False, False))


class BaseRowDecisionsTest(unittest.TestCase):
    def test_the_row_exits_zero_only_when_its_final_takes_and_shape_both_went_well(self) -> None:
        self.assertEqual([0, 2, 2, 2], [sides.row_exit(0, 0), sides.row_exit(2, 0), sides.row_exit(0, 2), sides.row_exit(2, 2)])

    def test_a_spec_without_the_findings_files_predates_them(self) -> None:
        self.assertTrue(sides.predates_shape_findings("object CorpusShapeSpec"))
        self.assertFalse(sides.predates_shape_findings('write("corpus-shape-pl.txt")'))

    def test_only_the_txt_files_are_findings(self) -> None:
        self.assertEqual(["a.txt", "c.txt"], sides.findings_files(["a.txt", "b.json", "c.txt"]))


class StorePlansTest(unittest.TestCase):
    def test_a_trace_is_named_by_the_recording_else_the_pin_else_none(self) -> None:
        import identity_takes_check_store as store
        self.assertEqual("takes-trace-pl-abc-nr1.gz", store.trace_name("pl", "abc", "r1", "9"))
        self.assertEqual("takes-trace-pl-abc-p9.gz", store.trace_name("pl", "abc", "", "9"))
        self.assertEqual("", store.trace_name("pl", "abc", "", ""))

    def test_a_result_is_stored_only_with_a_store_a_key_a_base_or_main_and_content(self) -> None:
        import identity_takes_check_store as store
        self.assertTrue(store.storable("s", "a", True, False, True))
        self.assertTrue(store.storable("s", "a", False, True, True))
        self.assertFalse(store.storable("s", "a", False, False, True))
        self.assertFalse(store.storable("", "a", True, True, True))
        self.assertFalse(store.storable("s", "", True, True, True))
        self.assertFalse(store.storable("s", "a", True, True, False))
        self.assertEqual(["/t/b-model.jsonl.gz", "/t/b-final.jsonl.gz"], store.trace_parts("/t", "b"))

    def test_the_ratchets_exit_is_said_only_when_it_failed(self) -> None:
        self.assertEqual("", runs.ratchet_warning("lbl", 0, "log"))
        self.assertEqual("::warning::lbl: the ratchet exited 3 (log)", runs.ratchet_warning("lbl", 3, "log"))


class VerdictPlansTest(unittest.TestCase):
    def setUp(self) -> None:
        import identity_takes_check_verdict as verdict
        self.verdict = verdict

    def test_the_gate_answers_skip_with_its_proofs_line_else_keeps_its_answer(self) -> None:
        self.assertEqual(("SKIP", "proof"), self.verdict.settled_answer("SKIP\nproof\n", "RUN", ""))
        self.assertEqual(("SKIP", ""), self.verdict.settled_answer("SKIP", "RUN", ""))
        self.assertEqual(("RUN", "old"), self.verdict.settled_answer("RUN\n", "RUN", "old"))

    def test_only_a_skip_in_enforce_mode_is_acted_on(self) -> None:
        self.assertTrue(self.verdict.enforcing("SKIP", "enforce"))
        self.assertFalse(self.verdict.enforcing("SKIP", "shadow"))
        self.assertFalse(self.verdict.enforcing("RUN", "enforce"))

    def test_a_diff_is_still_to_make_while_its_status_is_zero(self) -> None:
        self.assertTrue(self.verdict.not_yet_diffed(0))
        self.assertFalse(self.verdict.not_yet_diffed(2))


if __name__ == "__main__":
    unittest.main()
