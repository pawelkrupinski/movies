#!/usr/bin/env python3
"""scripts/land-precheck over a scratch repository: the rebase dry run names its conflicts, the hook's commit-rule and
linter checks run alone (PREPUSH_ONLY) over the range, the registry's lints for the pushed paths run in one sbt-warm
call, and the verdict is 0 (pass), 1 (a check refused) or 2 (could not check: agentctl queues the change anyway). Ported
from land-precheck-test.sh case for case, plus the command line (--base, --head, -h, a missing commit); the same cases
hold the shell tool and its Python rewrite (cli_harness.tool_path)."""
from __future__ import annotations

import os
import re
import sys
import unittest
from typing import Dict, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from land_precheck import TreeState, lint_command, tree_verdict  # noqa: E402

TOOL = cli_harness.tool_path("scripts/land_precheck.py", "scripts/land-precheck")
# The stub hook: its plan modes answer, its checks record what they were asked and fail on $HOOK_FAIL
HOOK = r'''#!/usr/bin/env bash
case "$1" in
    --lint-plan) grep -q '\.scala$' && printf 'worker:tools.ALintSpec\ncommon:tools.BLintSpec\n'
                 [ "${PREPUSH_GITOPS:-}" = 1 ] && printf 'worker:deploy.AGitopsSpec\n'; exit 0 ;;
    --compile-plan) grep -q '\.scala$' && printf 'worker/Test/compile\nworker/It/compile\n'; exit 0 ;;
    --coupling-plan|--quality-plan) grep -q '\.scala$' && echo selected; exit 0 ;;
esac
echo "hook $* only=$PREPUSH_ONLY asked=${PREPUSH_AFTER_LANDING:-} reuse=${PREPUSH_NO_REUSE:-} ratchets=${PREPUSH_RATCHETS_ONLY:-} class=${KINOWO_GOV_CLASS:-}" >> "$STUB_LOG"
[ -z "${GATES_FAIL:-}" ] || [ "${PREPUSH_ONLY%% *}" != pyquality ] || { echo "py quality: a new function past cognitive 10" >&2; exit 1; }
[ -z "${GATES_SLOW:-}" ] || [ "${PREPUSH_ONLY%% *}" != pyquality ] || sleep 30
[ -z "${RULES_SLOW:-}" ] || [ "${PREPUSH_ONLY%% *}" != allowlists ] || sleep 30
[ -z "${RATCHET_FAIL:-}" ] || [ -z "${PREPUSH_RATCHETS_ONLY:-}" ] || { echo "coupling: a package cycle edge" >&2; exit 1; }
[ -z "${RATCHET_HEADING:-}" ] || [ -z "${PREPUSH_RATCHETS_ONLY:-}" ] || { printf '\033[36m▸ pre-push\033[0m the red gate is not judged\n    WARN frozen-rows: 1 row\n    coupling: within x.tsv (1 rows)\nCOMPLEXITY GREW past c.tsv:\n  - cyclomatic a/B.scala:B.run: 11, past the limit 10\n! pre-push sbt FAILED (3s)\n' >&2; exit 1; }
[ -z "${RATCHET_SLOW:-}" ] || [ -z "${PREPUSH_RATCHETS_ONLY:-}" ] || sleep 30
[ -z "${HOOK_FAIL:-}" ] || [ -n "${PREPUSH_RATCHETS_ONLY:-}" ] || { echo "driftguards: abc123: Drift-Slice missing" >&2; exit 1; }
'''
# The stub sbt-warm: records its command and its governor class; a lint run (testOnly) fails on $SBT_FAIL with
# $SBT_OUT (and sleeps past its bound on $SBT_SLOW, the lint run alone), a compile on $COMPILE_FAIL with $COMPILE_OUT;
# each appends to the file $SBT_REWRITE / $COMPILE_REWRITE names
SBT_WARM = r'''#!/usr/bin/env bash
echo "sbt-warm $*" >> "$STUB_LOG"
echo "class=${KINOWO_GOV_CLASS:-}" >> "$STUB_LOG"
case "$*" in
    *testOnly*) [ -z "${SBT_SLOW:-}" ] || sleep 30; [ -z "${SBT_REWRITE:-}" ] || echo rewritten >> "$SBT_REWRITE"; [ -z "${SBT_OUT:-}" ] || echo "$SBT_OUT"; [ -z "${SBT_FAIL:-}" ] ;;
    *) [ -z "${COMPILE_REWRITE:-}" ] || echo rewritten >> "$COMPILE_REWRITE"; [ -z "${COMPILE_OUT:-}" ] || echo "$COMPILE_OUT"; [ -z "${COMPILE_FAIL:-}" ] ;;
esac
'''
RUN_SCRIPT_TESTS = r'''#!/usr/bin/env bash
echo "run-script-tests $*" >> "$STUB_LOG"
case "$*" in *--list*) i=1; while [ "$i" -le "${LIST_COUNT:-2}" ]; do printf 'scripts/t%s-test.sh\t-\t\n' "$i"; i=$((i + 1)); done; exit 0 ;; esac
[ -z "${SCRIPTTESTS_FAIL:-}" ] || { echo "FAIL 3s scripts/x-test.sh"; exit 1; }
'''
# infra/bin/fetch-gitops: records the call and where it puts the manifests, fails on $GITOPS_FAIL
FETCH_GITOPS = r'''#!/usr/bin/env bash
echo "fetch-gitops dest=${KINOWO_GITOPS_DEST:-}" >> "$STUB_LOG"
[ -z "${GITOPS_FAIL:-}" ] || { echo "could not reach github.com" >&2; exit 1; }
'''
STEP = r"^precheck (rebase|rules|gates|registry|compile|ratchets|lints) PASS \([0-9]+ s\)$"


class LandPrecheckTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.log = self.path("log")
        self.origin = self.repo("origin", "--bare", "-b", "main")
        self.checkout = self.repo("repo", "-b", "main")
        for name, text in (("scripts/hooks/pre-push", HOOK), ("scripts/sbt-warm", SBT_WARM),
                           ("scripts/run-script-tests", RUN_SCRIPT_TESTS), ("infra/bin/fetch-gitops", FETCH_GITOPS)):
            os.chmod(self.write(f"repo/{name}", text), 0o755)
        self.write("repo/notes.md", "one\n")
        self.commit_tree(self.checkout, "base")
        self.git(self.checkout, "remote", "add", "origin", self.origin)
        self.git(self.checkout, "push", "-q", "origin", "HEAD:main")
        self.git(self.checkout, "fetch", "-q", "origin")
        self.git(self.checkout, "checkout", "-qb", "change")
        self.write("repo/worker/A.scala", "object A\n")
        self.commit_tree(self.checkout, "a scala change")
        open(self.log, "w").close()

    def precheck(self, *args: str, **env: str) -> cli_harness.Done:
        # the caller's own bounds left out (a precheck run with PRECHECK_SCRIPTTESTS_MAX=200 ran this test with that cap)
        unset: Dict[str, Optional[str]] = {k: None for k in os.environ if k.startswith("PRECHECK_")}
        durations = {"RUN_SCRIPT_TESTS_DURATIONS": self.path("durations.tsv")}  # never the caller's own cache
        done = self.run_tool(*args, env={**unset, **durations, "STUB_LOG": self.log, **env}, cwd=self.checkout)
        self.output = done.output
        return done

    def logged(self) -> str:
        with open(self.log) as f:
            return f.read()

    def log_lines(self, prefix: str) -> list:
        return [line for line in self.logged().splitlines() if line.startswith(prefix)]

    def lint_calls(self) -> list:
        return [line for line in self.log_lines("sbt-warm") if "testOnly" in line]

    def reset_log(self) -> None:
        open(self.log, "w").close()

    def count(self, pattern: str, text: Optional[str] = None) -> int:
        return len(re.findall(pattern, self.output if text is None else text, re.M))

    def test_a_shallow_clone_is_refused_naming_the_unshallow_fix_before_any_step(self) -> None:
        self.git(self.checkout, "fetch", "-q", "--depth=1", "file://" + self.origin, "main")  # writes .git/shallow
        done = self.precheck()
        self.assertEqual(1, done.code, done.output)
        self.assertIn("git fetch --unshallow", done.output)
        self.assertEqual(0, self.count(STEP))

    # a clean change passes, every step named and timed
    def test_a_clean_change_passes_every_step_named_and_timed(self) -> None:
        done = self.precheck()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(6, self.count(STEP))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK PASS \([0-9]+ s\)$")

    def test_the_hook_runs_once_alone_on_the_rule_checks_never_reusing_a_pass(self) -> None:
        self.precheck()
        hooks = self.log_lines("hook")
        self.assertEqual(3, len(hooks), self.logged())
        self.assertRegex(hooks[0], r"--checks-only [0-9a-f]+\.\.[0-9a-f]+ only=allowlists driftguards newchecks "
                                   r"judgements shellcheck actionlint asked=driftguards actionlint reuse=1 ratchets=")
        self.assertNotRegex(self.logged(), "trailers|redgate")

    def test_the_sbt_ratchets_run_alone_as_a_landing_checks_jvm_when_production_scala_changed(self) -> None:
        self.precheck()
        self.assertRegex(self.log_lines("hook")[2], r"--checks-only [0-9a-f]+\.\.[0-9a-f]+ only=sbt asked= reuse=1 "
                                                    r"ratchets=1 class=check")
        self.assertEqual(1, self.count(r"^precheck ratchets PASS"))

    def test_a_failing_ratchet_is_exit_1_with_its_own_line_and_the_lints_still_run(self) -> None:
        done = self.precheck(RATCHET_FAIL="1")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck ratchets FAIL"))
        self.assertEqual(1, self.count(r"^    coupling: a package cycle edge$"))
        self.assertEqual(1, self.count(r"^precheck lints PASS"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: ratchets \([0-9]+ s\)$")

    def test_a_ratchet_run_past_its_bound_is_unchecked(self) -> None:
        done = self.precheck(RATCHET_SLOW="1", PRECHECK_RATCHET_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck ratchets UNCHECKED"))

    def test_a_change_selecting_no_ratchet_skips_it_and_starts_no_second_hook(self) -> None:
        self.git(self.checkout, "reset", "-q", "--hard", "HEAD~1")
        self.write("repo/notes.md", "two\n")
        self.commit_tree(self.checkout, "notes only")
        done = self.precheck()
        self.assertEqual(1, self.count(r"^precheck ratchets SKIP \([0-9]+ s\)$"), done.output)
        self.assertEqual(2, len(self.log_lines("hook")), "the rules and the gates, no ratchet hook")

    # the gates: the hook's quality ratchets and generated-file checks, alone, selected by the hook's own path plan
    def test_the_gates_run_the_hooks_quality_and_generated_file_checks_alone_after_the_rules(self) -> None:
        self.precheck()
        gates = self.log_lines("hook")[1]
        self.assertRegex(gates, r"--checks-only [0-9a-f]+\.\.[0-9a-f]+ only=pyquality jsquality mobilequality configquality "
                                r"nosync shellgate concepts catalogue dashboards metricalerts asked= reuse=1 ratchets=")
        self.assertEqual(1, self.count(r"^precheck gates PASS"))

    def test_a_failing_gate_is_exit_1_with_its_own_line_and_the_other_steps_still_run(self) -> None:
        done = self.precheck(GATES_FAIL="1")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck gates FAIL"))
        self.assertEqual(1, self.count(r"^    py quality: a new function past cognitive 10$"))
        self.assertEqual(1, self.count(r"^precheck lints PASS"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: gates \([0-9]+ s\)$")

    def test_a_gates_run_past_its_bound_is_unchecked(self) -> None:
        done = self.precheck(GATES_SLOW="1", PRECHECK_GATES_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck gates UNCHECKED"))

    def test_gates_only_runs_the_gates_and_nothing_else(self) -> None:
        done = self.precheck("--gates-only")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, len(self.log_lines("hook")), self.logged())
        self.assertEqual(0, self.count("precheck (rebase|rules|ratchets|lints)"))
        self.assertEqual(1, self.count(r"^precheck gates PASS"))
        self.assertEqual([], self.log_lines("sbt-warm"))
        done = self.precheck("--gates-only", GATES_FAIL="1")
        self.assertEqual(1, done.code, done.output)

    def test_it_asks_for_the_two_cheap_checks_that_run_after_landing(self) -> None:
        # the owner, 2026-12-03: the drift guards and actionlint left the landing check for Main's rows; at seconds a
        # change they stay here, so a commit message Main's commit rules would refuse comes back before the queue
        self.precheck()
        self.assertIn("asked=driftguards actionlint ", self.log_lines("hook")[0])

    def test_the_selected_lints_run_in_one_sbt_warm_call_admitted_as_a_landing_checks_jvm(self) -> None:
        self.precheck()
        self.assertEqual(["sbt-warm worker/Test/compile; worker/It/compile",
                          "sbt-warm common/Test/testOnly tools.BLintSpec; "
                          "worker/Test/testOnly tools.ALintSpec deploy.AGitopsSpec"], self.log_lines("sbt-warm"))
        self.assertEqual(["class=check", "class=check"], self.log_lines("class="))

    def test_a_governor_class_already_set_is_kept(self) -> None:
        self.precheck(KINOWO_GOV_CLASS="measure")
        self.assertEqual(["class=measure", "class=measure"], self.log_lines("class="))

    def test_the_bounds_end_a_run_past_them_as_unchecked(self) -> None:
        done = self.precheck(RULES_SLOW="1", PRECHECK_RULES_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck rules UNCHECKED"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK UNCHECKED: rules \([0-9]+ s\)$")
        self.assertEqual(1, self.count(r"^precheck lints PASS"), "the lints still run after an unchecked rules step")

    # a refusal
    def test_a_failing_commit_rule_is_exit_1_with_the_hooks_own_line(self) -> None:
        done = self.precheck(HOOK_FAIL="1")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count("precheck rules FAIL"))
        self.assertEqual(1, self.count("Drift-Slice missing"))
        self.assertEqual(1, self.count(r"^    driftguards: abc123: Drift-Slice missing$"), "indented four spaces")
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: rules \([0-9]+ s\)$")

    def test_a_refused_change_runs_nothing_slow_the_lints_are_skipped_as_refused_already(self) -> None:
        self.precheck(HOOK_FAIL="1")
        self.assertEqual([], self.log_lines("sbt-warm"))
        self.assertEqual(1, self.count(r"^precheck lints SKIP \(0 s\): refused already by rules$"))
        self.assertEqual(1, self.count(r"^precheck ratchets SKIP \(0 s\): refused already by rules$"))
        self.assertEqual(1, self.count(r"^precheck gates SKIP \(0 s\): refused already by rules$"))
        self.assertEqual([], self.log_lines("fetch-gitops"))

    # the compile: the touched modules' test configs, once, before the ratchets and the lints that read what it built
    def test_the_touched_modules_test_configs_compile_in_one_sbt_warm_call_before_the_ratchets_and_lints(self) -> None:
        done = self.precheck()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("sbt-warm worker/Test/compile; worker/It/compile", self.log_lines("sbt-warm")[0])
        names = re.findall(r"^precheck (\w+) ", done.stdout, re.M)
        self.assertLess(names.index("compile"), names.index("ratchets"))
        self.assertLess(names.index("compile"), names.index("lints"))

    def test_a_compile_error_is_exit_1_with_its_own_lines_and_ends_the_sbt_steps_as_refused_already(self) -> None:
        out = "[error] -- [E006] Not Found Error: identity/src/test/scala/A.scala:12:4\n[info] Compiling 3 Scala sources"
        done = self.precheck(COMPILE_FAIL="1", COMPILE_OUT=out)
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck compile FAIL"))
        self.assertEqual(1, self.count(r"^    \[error\] -- \[E006\] Not Found Error: identity/src/test/scala/A.scala:12:4$"))
        self.assertEqual(1, self.count(r"^precheck ratchets SKIP \(0 s\): refused already by compile$"))
        self.assertEqual(1, self.count(r"^precheck lints SKIP \(0 s\): refused already by compile$"))
        self.assertEqual(1, len(self.log_lines("sbt-warm")), "the lints' sbt run never started")
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: compile \([0-9]+ s\)$")

    def test_a_compile_past_its_bound_is_unchecked_and_the_other_steps_still_run(self) -> None:
        self.write("repo/scripts/sbt-warm", SBT_WARM.replace('echo "sbt-warm', "sleep 30\necho \"sbt-warm", 1))
        done = self.precheck(PRECHECK_COMPILE_SECONDS="1", PRECHECK_LINT_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck compile UNCHECKED"))
        self.assertEqual(1, self.count(r"^precheck ratchets PASS"))

    def test_a_change_compiling_nothing_skips_the_compile(self) -> None:
        self.git(self.checkout, "reset", "-q", "--hard", "HEAD~1")
        self.write("repo/notes.md", "two\n")
        self.commit_tree(self.checkout, "notes only")
        done = self.precheck()
        self.assertEqual(1, self.count(r"^precheck compile SKIP \([0-9]+ s\)$"), done.output)
        self.assertEqual([], [line for line in self.log_lines("sbt-warm") if "compile" in line])

    def test_a_failing_lint_is_exit_1(self) -> None:
        done = self.precheck(SBT_FAIL="1", SBT_OUT="[info] *** FAILED *** x")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count("precheck lints FAIL"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: lints \([0-9]+ s\)$")

    def test_a_check_that_rewrites_a_tracked_file_fails_the_precheck_naming_it(self) -> None:
        done = self.precheck(SBT_REWRITE="notes.md")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count("precheck tree FAIL"), done.output)
        self.assertIn("notes.md", done.output)
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: tree \([0-9]+ s\)$")

    def test_checks_that_leave_the_tree_alone_pass_the_tree_step(self) -> None:
        done = self.precheck()
        self.assertEqual(1, self.count(r"^precheck tree PASS \([0-9]+ s\)$"), done.output)

    def test_a_check_that_rewrites_a_file_dirty_before_the_run_is_still_caught(self) -> None:
        self.write("repo/notes.md", "edited before\n")
        done = self.precheck(SBT_REWRITE="notes.md")
        self.assertEqual(1, self.count("precheck tree FAIL"), done.output)
        self.assertIn("notes.md", done.output)

    def test_a_compile_that_fails_after_rewriting_a_file_is_caught_too(self) -> None:
        done = self.precheck(COMPILE_FAIL="1", COMPILE_REWRITE="notes.md")
        self.assertEqual(1, self.count("precheck compile FAIL"), done.output)
        self.assertEqual(1, self.count("precheck tree FAIL"), done.output)

    def test_a_tree_dirty_before_the_run_is_not_blamed_on_a_check(self) -> None:
        self.write("repo/notes.md", "edited before\n")
        done = self.precheck()
        self.assertEqual(1, self.count(r"^precheck tree PASS"), done.output)

    def test_the_fails_lines_are_the_failures_never_the_specs_that_passed(self) -> None:
        spec_out = "\n".join([
            "[info] ASpec:",
            "[info] - should pass first",
            "[info] - should take temp files through the helper *** FAILED ***",
            '[info]   List("x.sh:3") was not empty (ASpec.scala:88)',
            "[info]   at some.Frame(Frame.scala:1)",
            "[info] - should pass after",
            "[error] Failed tests:",
            "[error] \tdeploy.ASpec"])
        self.precheck(SBT_FAIL="1", SBT_OUT=spec_out)
        self.assertEqual(1, self.count(r"should take temp files through the helper \*\*\* FAILED"))
        self.assertEqual(1, self.count(r"was not empty \(ASpec.scala:88\)"))
        self.assertEqual(1, self.count("deploy.ASpec"))
        self.assertEqual(0, self.count("should pass|some.Frame"))
        self.assertEqual(1, self.count(r"^    \[info\] - should take temp files through the helper \*\*\* FAILED"),
                         "the detail lines indented four spaces")

    def test_a_clue_of_several_lines_is_kept_whole_with_no_stack_frame_after_it(self) -> None:
        spec_out = "\n".join([
            "[info] - should neither sleep to wait nor time anything *** FAILED ***",
            "[info]   These Python-test lines sleep to wait or time something, or allowlist the line with why:",
            "[info]   android/scripts/x_test.py:106: a line named why",
            '[info]   Vector("android/scripts/x_test.py:106: a line named why") was not empty (ASpec.scala:211)',
            "[info]   at some.Frame(Frame.scala:1)",
            "[info] - should pass after"])
        self.precheck(SBT_FAIL="1", SBT_OUT=spec_out)
        self.assertEqual(1, self.count(r"^    \[info\]   android/scripts/x_test.py:106: a line named why$"))
        self.assertEqual(1, self.count(r"was not empty \(ASpec.scala:211\)"))
        self.assertEqual(0, self.count("should pass|some.Frame"))

    def test_a_long_clue_keeps_at_most_twenty_lines_of_it(self) -> None:
        clue = [f"[info]   reason {n}" for n in range(30)]
        self.precheck(SBT_FAIL="1", SBT_OUT="\n".join(["[info] - should x *** FAILED ***", *clue]))
        self.assertEqual(20, self.count(r"^    \[info\]   reason "))

    def test_sbt_output_with_no_recognised_failure_is_shown_whole(self) -> None:
        self.precheck(SBT_FAIL="1", SBT_OUT="something odd happened")
        self.assertEqual(1, self.count(r"^precheck lints FAIL"))
        self.assertEqual(1, self.count(r"^    something odd happened$"))

    def test_sbt_that_could_not_run_is_exit_2_could_not_check(self) -> None:
        done = self.precheck(SBT_FAIL="1", SBT_OUT="sbt server did not start within 90 seconds")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count("precheck lints UNCHECKED"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK UNCHECKED: lints \([0-9]+ s\)$")

    def test_a_failed_test_beside_a_connection_line_is_still_a_refusal(self) -> None:
        done = self.precheck(SBT_FAIL="1", SBT_OUT="[info] - x *** FAILED ***\nserver disconnected")
        self.assertEqual(1, done.code, done.output)

    def test_a_lint_run_past_its_bound_is_unchecked(self) -> None:
        done = self.precheck(SBT_SLOW="1", PRECHECK_LINT_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count("precheck lints UNCHECKED"))

    def test_the_steps_that_ran_are_both_named_when_one_refuses_and_none_unchecked(self) -> None:
        done = self.precheck(SBT_FAIL="1", SBT_OUT="[info] - x *** FAILED ***")
        self.assertEqual(1, self.count(r"^precheck rebase PASS"))
        self.assertEqual(1, self.count(r"^precheck rules PASS"))
        self.assertEqual(1, done.code)

    # a changed script: its self-tests run here, so the landing check's scripttests row is not the first to refuse it
    def script_change(self, path: str = "scripts/ci/x.sh") -> None:
        self.write(f"repo/{path}", "echo x\n")
        self.commit_tree(self.checkout, "a script change")

    def test_a_changed_script_runs_its_self_tests_changed_since_the_merge_base(self) -> None:
        self.script_change()
        done = self.precheck()
        self.assertEqual(0, done.code, done.output)
        base = self.git(self.checkout, "merge-base", "origin/main", "HEAD").strip()
        self.assertEqual([f"run-script-tests --changed {base} --list", f"run-script-tests --changed {base}"],
                         self.log_lines("run-script-tests"))
        self.assertEqual(1, self.count(r"^precheck scripttests PASS \([0-9]+ s\)$"))

    def test_a_failing_self_test_is_exit_1_naming_its_file_first(self) -> None:
        self.script_change()
        done = self.precheck(SCRIPTTESTS_FAIL="1")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck scripttests FAIL"))
        self.assertEqual(1, self.count(r"^    FAIL 3s scripts/x-test.sh$"))
        self.assertEqual(1, self.count(r"^precheck lints PASS"), "the sbt steps still run")
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: scripttests \([0-9]+ s\)$")

    def test_a_change_selecting_more_self_tests_than_the_cap_runs_those_fitting_the_budget_its_own_first(self) -> None:
        # 2026-12-12: 12 of 7 days' 21 landing-check scripttests refusals were changes past the cap, which ran none here
        self.script_change("scripts/t31.sh")
        self.write("durations.tsv", "".join(f"scripts/t{i}-test.sh\t{i}\n" for i in range(1, 31)) + "scripts/t31-test.sh\t3\n")
        done = self.precheck(LIST_COUNT="31", PRECHECK_SCRIPTTESTS_BUDGET="3")
        self.assertEqual(0, done.code, done.output)
        base = self.git(self.checkout, "merge-base", "origin/main", "HEAD").strip()
        run = [f"scripts/t{i}-test.sh" for i in (31, 1, 2, 3)]  # its own first, then the quickest, each ending by 3 s
        self.assertEqual(f"run-script-tests --changed {base} {' '.join(run)}", self.log_lines("run-script-tests")[1])
        self.assertEqual(1, self.count(r"^precheck scripttests PASS \([0-9]+ s\): 4 of 31 selected self-tests ran within "
                                       r"the 3 s budget \(own first, then the quickest\), 27 left to the landing check$"))
        self.reset_log()
        self.assertEqual(0, self.precheck(LIST_COUNT="12", PRECHECK_SCRIPTTESTS_MAX="12").code)
        self.assertEqual(f"run-script-tests --changed {base}", self.log_lines("run-script-tests")[1],
                         "twelve is within a cap of twelve: all of them, none named")

    def test_the_self_tests_run_after_the_sbt_steps_so_a_governor_wait_never_holds_a_refusal_back(self) -> None:
        self.script_change()
        done = self.precheck()
        steps = re.findall(r"^precheck (\w+) ", done.stdout, re.M)
        self.assertEqual(["rebase", "rules", "gates", "registry", "compile", "ratchets", "lints", "scripttests", "tree"], steps)

    def test_a_self_test_run_past_its_bound_is_unchecked(self) -> None:
        self.script_change()
        self.write("repo/scripts/run-script-tests", RUN_SCRIPT_TESTS + "sleep 30\n")
        done = self.precheck(PRECHECK_SCRIPTTESTS_SECONDS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck scripttests UNCHECKED"))

    def test_a_change_under_no_script_root_runs_the_self_tests_it_selects_within_the_budget(self) -> None:
        # 2026-12-12: 4 of 7 days' 21 landing-check scripttests refusals were spec changes selecting lint-registry-test.sh
        self.precheck()
        base = self.git(self.checkout, "merge-base", "origin/main", "HEAD").strip()
        self.assertEqual(f"run-script-tests --changed {base} scripts/t1-test.sh scripts/t2-test.sh",
                         self.log_lines("run-script-tests")[1])
        self.assertEqual(1, self.count(r"^precheck scripttests PASS \([0-9]+ s\): 2 of 2 selected"))
        self.reset_log()
        self.precheck(LIST_COUNT="0")
        self.assertEqual(1, len(self.log_lines("run-script-tests")), "listed, nothing to run")
        self.assertEqual(1, self.count(r"^precheck scripttests SKIP \([0-9]+ s\)$"))

    def test_a_refused_rebase_or_rule_skips_the_self_tests(self) -> None:
        self.script_change()
        self.precheck(HOOK_FAIL="1")
        self.assertEqual([], self.log_lines("run-script-tests"))
        self.assertEqual(1, self.count(r"^precheck scripttests SKIP \(0 s\): refused already by rules"))

    # a refusal names what failed: the NOT LANDED line quotes a refused step's first two lines
    def test_a_refused_ratchet_names_its_kind_and_key_first_without_the_hooks_chatter(self) -> None:
        done = self.precheck(RATCHET_HEADING="1")
        self.assertEqual(1, done.code, done.output)
        detail = done.output.split("precheck ratchets FAIL")[1].splitlines()[1:3]
        self.assertEqual(["    failed checks: sbt",
                          "    COMPLEXITY GREW past c.tsv: cyclomatic a/B.scala:B.run: 11, past the limit 10"], detail)
        self.assertNotIn("red gate", done.output)
        self.assertNotIn("frozen-rows", done.output)

    def test_a_change_selecting_no_lint_skips_the_lints(self) -> None:
        self.git(self.checkout, "reset", "-q", "--hard", "HEAD~1")
        self.write("repo/notes.md", "two\n")
        self.commit_tree(self.checkout, "notes only")
        done = self.precheck(GITOPS_FAIL="1")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck lints SKIP \([0-9]+ s\)$"))
        self.assertEqual([], self.log_lines("sbt-warm"))

    def test_a_new_spec_with_no_lint_registry_row_is_refused_naming_it_in_the_shape_agentctl_reads(self) -> None:
        """AmondoClientSpec (2026-12-12): no registry row, the lints passed, the landing check's sbt step refused it."""
        os.chmod(self.write("repo/scripts/hooks/lint-registry-missing", "#!/bin/sh\necho scrapers:clients.NewSpec\n"), 0o755)
        self.write("repo/scrapers/src/test/scala/clients/NewSpec.scala", "class NewSpec\n")
        self.commit_tree(self.checkout, "a spec")
        done = self.precheck()
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck registry FAIL"))
        self.assertEqual(1, self.count(r"^    - scrapers:clients\.NewSpec has no lint-registry row.* \*\*\* FAILED \*\*\*$"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: registry ")

    def test_a_change_with_no_spec_or_registry_path_never_asks_the_registry(self) -> None:
        os.chmod(self.write("repo/scripts/hooks/lint-registry-missing", "#!/bin/sh\necho scrapers:clients.NewSpec\n"), 0o755)
        done = self.precheck()
        self.assertEqual(0, done.code, done.output)

    # the rebase dry run
    def conflicting_change(self) -> str:
        self.git(self.checkout, "checkout", "-q", "-b", "other", "origin/main")
        self.write("repo/notes.md", "two\n")
        self.git(self.checkout, "commit", "-qam", "main's notes")
        self.git(self.checkout, "push", "-q", "origin", "HEAD:main")
        self.git(self.checkout, "checkout", "-q", "change")
        self.write("repo/notes.md", "three\n")
        self.git(self.checkout, "commit", "-qam", "the change's notes")
        self.git(self.checkout, "fetch", "-q", "origin")
        return self.git(self.checkout, "rev-parse", "HEAD")

    def test_every_step_judges_the_rebased_head_when_main_moved_a_file_the_change_never_touched(self) -> None:
        self.git(self.checkout, "checkout", "-q", "-b", "other", "origin/main")
        self.write("repo/notes.md", "two\n")
        self.git(self.checkout, "commit", "-qam", "main moved a ratchet table")
        self.git(self.checkout, "push", "-q", "origin", "HEAD:main")
        self.git(self.checkout, "checkout", "-q", "change")
        self.git(self.checkout, "fetch", "-q", "origin")
        branch_head = self.git(self.checkout, "rev-parse", "HEAD")
        main = self.git(self.checkout, "rev-parse", "origin/main")
        done = self.precheck()
        self.assertEqual(0, done.code, done.output)
        ranges = re.findall(r"hook --checks-only (\w+)\.\.(\w+) ", self.logged())
        self.assertTrue(ranges)
        for base, head in ranges:
            self.assertEqual(main, base)
            self.assertNotEqual(branch_head, head, "the range ends at the branch as it is, not as rebased")
            self.assertEqual(main, self.git(self.checkout, "rev-parse", f"{head}^"))
            self.assertEqual("two", self.git(self.checkout, "show", f"{head}:notes.md").strip())

    def test_a_conflict_with_origin_main_is_exit_1_the_file_named(self) -> None:
        before = self.conflicting_change()
        done = self.precheck()
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, self.count("conflicts with origin/main in: notes.md "))
        self.assertEqual(1, self.count(r"^precheck rebase FAIL"))
        self.assertIn("rebase onto origin/main and resolve them before landing", done.output)
        self.assertEqual(before, self.git(self.checkout, "rev-parse", "HEAD"), "the branch is left as it was")
        self.assertEqual("change", self.git(self.checkout, "rev-parse", "--abbrev-ref", "HEAD").strip())
        self.assertEqual("", self.git(self.checkout, "status", "--porcelain"), "nothing done on the tree")

    def test_a_refused_rebase_ends_the_precheck_no_sbt_run(self) -> None:
        self.conflicting_change()
        done = self.precheck()
        self.assertEqual([], self.log_lines("sbt-warm"))
        self.assertEqual(1, self.count(r"^precheck lints SKIP \(0 s\): refused already by rebase$"))
        self.assertRegex(done.stdout.splitlines()[-1], r"^PRECHECK FAIL: rebase \([0-9]+ s\)$")

    def test_a_change_already_on_the_base_passes_the_rebase_without_a_replay(self) -> None:
        done = self.precheck("--base", "HEAD")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, self.count(r"^precheck rebase PASS"))

    # the GitOps manifests
    def test_the_gitops_manifests_are_fetched_once_into_the_checkouts_infra_kubernetes(self) -> None:
        self.precheck()
        fetched = self.log_lines("fetch-gitops")
        self.assertEqual(1, len(fetched), self.logged())
        self.assertRegex(fetched[0], r"^fetch-gitops dest=.*/infra/kubernetes$")
        self.assertEqual(["sbt-warm common/Test/testOnly tools.BLintSpec; "
                          "worker/Test/testOnly tools.ALintSpec deploy.AGitopsSpec"], self.lint_calls())

    def test_a_failed_fetch_leaves_the_gitops_reading_specs_to_the_hook(self) -> None:
        done = self.precheck(GITOPS_FAIL="1")
        self.assertEqual(1, self.count(r"^precheck lints PASS"), done.output)
        self.assertEqual(["sbt-warm common/Test/testOnly tools.BLintSpec; worker/Test/testOnly tools.ALintSpec"],
                         self.lint_calls())

    def test_an_inherited_prepush_gitops_selects_nothing_when_the_fetch_fails(self) -> None:
        self.precheck(PREPUSH_GITOPS="1", GITOPS_FAIL="1")
        self.assertEqual(["sbt-warm common/Test/testOnly tools.BLintSpec; worker/Test/testOnly tools.ALintSpec"],
                         self.lint_calls())

    # the command line
    def test_base_and_head_name_the_range_the_hook_checks(self) -> None:
        head = self.git(self.checkout, "rev-parse", "HEAD").strip()
        base = self.git(self.checkout, "rev-parse", "origin/main").strip()
        done = self.precheck("--base", base, "--head", head)
        self.assertEqual(0, done.code, done.output)
        self.assertIn(f"--checks-only {base}..{head} ", self.logged())

    def test_the_help_prints_the_header_and_exits_0(self) -> None:
        for flag in ("-h", "--help"):
            done = self.precheck(flag)
            self.assertEqual(0, done.code, done.output)
            self.assertIn("THE FAST PRECHECK", done.stdout)
            self.assertIn("scripts/land-precheck [--base <ref>] [--head <ref>]", done.stdout)
            self.assertIn("Bounds: PRECHECK_RULES_SECONDS (300), PRECHECK_GATES_SECONDS (240), PRECHECK_COMPILE_SECONDS (420), PRECHECK_SCRIPTTESTS_SECONDS (300), PRECHECK_SCRIPTTESTS_MAX (30 tests), PRECHECK_SCRIPTTESTS_BUDGET (30 s), PRECHECK_RATCHET_SECONDS (180), PRECHECK_LINT_SECONDS (300).", done.stdout)
            self.assertNotIn("set -uo", done.stdout)

    def test_an_unknown_argument_is_a_usage_error_2(self) -> None:
        done = self.precheck("--frobnicate")
        self.assertEqual(2, done.code, done.output)
        self.assertEqual("land-precheck: unknown argument --frobnicate\nland-precheck: see land-precheck --help\n",
                         done.stderr)
        self.assertEqual("", self.logged())

    def test_a_flag_without_its_value_is_a_usage_error_2(self) -> None:
        done = self.precheck("--base")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("land-precheck: --base needs a value", done.stderr)

    def test_a_missing_commit_is_a_failure_named(self) -> None:
        done = self.precheck("--base", "no-such-ref")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual("land-precheck: no commit no-such-ref\n", done.stderr)
        done = self.precheck("--head", "no-such-ref")
        self.assertEqual("land-precheck: no commit no-such-ref\n", done.stderr)

    def test_it_runs_from_a_subdirectory_of_the_checkout(self) -> None:
        os.makedirs(self.path("repo/worker"), exist_ok=True)
        done = self.run_tool(env={"STUB_LOG": self.log}, cwd=self.path("repo/worker"))
        self.assertEqual(0, done.code, done.output)

    def test_it_leaves_no_temporary_file_behind(self) -> None:
        tmp = self.path("tmp")
        os.makedirs(tmp)
        self.run_tool(env={"STUB_LOG": self.log, "TMPDIR": tmp}, cwd=self.checkout)
        self.assertEqual([], os.listdir(tmp))


class TreeVerdictTest(unittest.TestCase):
    def test_the_tree_step_passes_only_on_two_equal_readings_and_never_on_a_failed_git(self) -> None:
        clean, dirty = TreeState("", "e3b0"), TreeState(" M notes.md\n", "9f86")
        self.assertEqual(["PASS", "FAIL", "FAIL", "UNCHECKED", "UNCHECKED"],
                         [tree_verdict(clean, clean), tree_verdict(clean, dirty), tree_verdict(dirty, TreeState(dirty.names, "60303")),
                          tree_verdict(None, clean), tree_verdict(clean, None)])


class LintCommandTest(unittest.TestCase):
    def test_every_module_the_hook_runs_lints_in_is_run_here_too(self) -> None:
        plan = "http:tools.HttpLintSpec\ncommon:tools.BLintSpec\nworker:tools.ALintSpec\nworker:deploy.AGitopsSpec\n"
        self.assertEqual("http/Test/testOnly tools.HttpLintSpec; common/Test/testOnly tools.BLintSpec; "
                         "worker/Test/testOnly tools.ALintSpec deploy.AGitopsSpec", lint_command(plan))


class WritesNoBytecodeTest(unittest.TestCase):
    def test_the_tool_leaves_no_pycache_in_the_checkout_beside_a_run_script_tests_run(self) -> None:
        # run-script-tests' tree check reads a __pycache__ made by a concurrent precheck as a test's POLLUTE: the tool's own
        # imports of scripts/lib write none. PYTHONPYCACHEPREFIX sends any bytecode the interpreter does write to a scratch
        # directory, so the checkout is not touched by this test and the directory is empty exactly when none was written.
        import subprocess
        import tempfile
        with tempfile.TemporaryDirectory() as prefix:
            env = {k: v for k, v in os.environ.items() if k != "PYTHONDONTWRITEBYTECODE"}
            env["PYTHONPYCACHEPREFIX"] = prefix
            subprocess.run([sys.executable, os.path.join(os.path.dirname(os.path.abspath(__file__)), "land_precheck.py"), "--help"],
                           env=env, capture_output=True, check=False)
            scripts = os.path.dirname(os.path.abspath(__file__)).lstrip(os.sep)  # the prefix mirrors a source's absolute path
            written = [os.path.join(top, name) for top, _, names in os.walk(prefix) for name in names if scripts in top]
            self.assertEqual([], written)


if __name__ == "__main__":
    unittest.main()
