#!/usr/bin/env python3
"""scripts/lane-handback-check, black-box, against a scratch repository (a bare origin, a checkout whose lane commit
changes production code and its test): each of the five checks fails once with everything else present (a recorded
fail-before, an identity what-if of every country published, a green testUnit run, clean commit rules, no sbt server),
and the complete lane exits 0. fail-before's own record is checked in memory."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from seams import tool_files  # noqa: E402

import fail_before  # noqa: E402  (this directory, first on sys.path when the test runs as a script)

TOOL = cli_harness.tool_path("scripts/lane_handback_check.py", "scripts/lane-handback-check")
GH = '''
case "$1 $2" in
  "run list") cat "$GH_RUNS" ;;
  "release view") cat "$GH_ASSETS" ;;
  *) exit 1 ;;
esac
'''
SBT_WARM = '''#!/bin/sh
if [ -e "$PWD/.sbt-up" ]; then echo "this checkout ($PWD): server pid 4242"; else echo "this checkout ($PWD): no server"; fi
'''
IMPACT = ("import os, sys\npaths = '' if sys.stdin.isatty() else sys.stdin.read()\n"
          "if paths.strip():\n    print('pl' if os.path.exists('.gained-reaches') else '')\n"
          "else:\n    print('pl,us' if os.path.exists('.impact') else '')\n")
RULES = 'import os, sys\nif os.path.exists(".rules-bad"):\n    print("driftguards: Gauges: trailer missing", file=sys.stderr)\n    sys.exit(1)\n'
GATES = 'import os, sys\nif os.path.exists(".gates-bad"):\n    print("precheck gates FAIL (3 s)\\n    py quality: a new function past cognitive 10")\n    sys.exit(1)\nif os.path.exists(".gates-slow"):\n    sys.exit(2)\n'
ASSET = "what-if-verdict-0123456789abcdef0123456789abcdef.json"
GOOD_RUNS = '[{"conclusion": "success", "displayTitle": "sbt testUnit"}]'


class LaneHandbackCheckTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        _, self.checkout = self.origin_and_checkout()
        self.sandbox("repo", "scripts/lane_handback_check.py")
        for name, text in (("scripts/ci/identity_impact.py", IMPACT), ("scripts/ci/commit_rules.py", RULES),
                           ("scripts/sbt-warm", SBT_WARM), ("scripts/land-precheck", "#!/usr/bin/env python3\n" + GATES)):
            self.write(f"repo/{name}", text)
        os.chmod(self.path("repo/scripts/sbt-warm"), 0o755)
        os.chmod(self.path("repo/scripts/land-precheck"), 0o755)
        self.write("repo/.git/info/exclude", ".*\n")  # the cases' marker files are no work of the lane
        self.commit_tree(self.checkout, "base")
        self.git(self.checkout, "push", "-q", "origin", "main")
        self.git(self.checkout, "fetch", "-q", "origin")
        self.write("repo/web/src/main/Foo.scala", "object Foo\n")
        self.write("repo/web/src/test/FooSpec.scala", "class FooSpec\n")
        self.head = self.commit_tree(self.checkout, "Foo, with its spec")
        self.write("proven.tsv", self.head + "\n")
        self.fakes.script("gh", GH)
        self.write("runs.json", GOOD_RUNS)
        self.write("assets.txt", ASSET + "\n")
        self.env_extra = {"KINOWO_FAIL_BEFORE_PROVEN": self.path("proven.tsv"), "KINOWO_IDENTITY_CACHE": self.path("identity-cache"),
                          "GH_RUNS": self.path("runs.json"), "GH_ASSETS": self.path("assets.txt")}

    def check(self) -> cli_harness.Done:
        return self.run_tool(self.checkout, env=self.env_extra, cwd=self.checkout)

    def record_what_if(self, **line: str) -> None:
        fields = {"verdict": "done", "moved": "0", "mode": "whole,final", "asset": ASSET, **line}
        text = "".join(f"{cc}\t{fields['verdict']}\t2026-12-03\tdiff.tsv\t{fields['moved']}\t{fields['mode']}\t{fields['asset']}\n"
                       for cc in ("pl", "de", "uk", "es", "us"))
        self.write(f"identity-cache/what-if-verdicts/{self.head}-{'0' * 40}.tsv", text)

    def record_what_if_for(self, head: str) -> None:
        now, self.head = self.head, head
        self.record_what_if()
        self.head = now

    def assertMissing(self, done: cli_harness.Done, fragment: str) -> None:
        self.assertEqual(1, done.code, done.output)
        self.assertIn("MISSING", done.output)
        self.assertIn(fragment, done.output)

    def test_a_lane_with_all_its_evidence_exits_zero(self) -> None:
        done = self.check()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("all evidence present", done.output)

    def test_production_code_with_no_recorded_fail_before_is_missing(self) -> None:
        os.remove(self.path("proven.tsv"))
        self.assertMissing(self.check(), "no recorded fail-before")

    def test_production_code_with_no_test_commit_is_missing(self) -> None:
        self.git(self.checkout, "reset", "-q", "--hard", "origin/main")
        self.write("repo/web/src/main/Bar.scala", "object Bar\n")
        self.head = self.commit_tree(self.checkout, "Bar, untested")
        self.assertMissing(self.check(), "no commit touches a test source")

    def test_a_test_support_modules_src_main_is_a_test_source_not_production(self) -> None:
        self.git(self.checkout, "reset", "-q", "--hard", "origin/main")
        self.write("repo/web/src/main/Bar.scala", "object Bar\n")
        self.write("repo/testkit/src/main/scala/Guard.scala", "object Guard\n")
        self.head = self.commit_tree(self.checkout, "Bar, its guard in testkit")
        self.write("proven.tsv", self.head + "\n")
        done = self.check()
        self.assertEqual(0, done.code, done.output)
        os.remove(self.path("proven.tsv"))
        self.git(self.checkout, "reset", "-q", "--hard", "origin/main")
        self.write("repo/testkit/src/main/scala/Guard2.scala", "object Guard2\n")
        self.head = self.commit_tree(self.checkout, "a guard alone")
        done = self.check()
        self.assertEqual(0, done.code, "no production code, so no fail-before owed\n" + done.output)

    def test_identity_paths_without_a_what_if_verdict_are_missing(self) -> None:
        self.write("repo/.impact", "")
        self.assertMissing(self.check(), "no identity-what-if verdict is recorded")

    def test_identity_paths_with_every_country_published_pass(self) -> None:
        self.write("repo/.impact", "")
        self.record_what_if()
        self.assertEqual(0, self.check().code)

    def test_a_what_if_that_moved_takes_or_is_unpublished_is_missing(self) -> None:
        self.write("repo/.impact", "")
        self.record_what_if(moved="3")
        self.assertMissing(self.check(), "3 take(s) moved")
        self.record_what_if(asset="what-if-verdict-ffffffffffffffffffffffffffffffff.json")
        self.assertMissing(self.check(), "is not published")

    def test_no_full_unit_run_is_missing(self) -> None:
        self.write("runs.json", "[]")
        self.assertMissing(self.check(), "no full unit run")

    def test_a_unit_log_written_after_the_head_stands_for_the_ci_run(self) -> None:
        self.write("runs.json", "[]")
        log = self.write("unit.log", "[info] Passed: Total 9, Failed 0, Errors 0, Passed 9\n")
        os.utime(log, (4102444800, 4102444800))  # 2100: after the commit
        done = self.run_tool(self.checkout, "--unit-log", log, env=self.env_extra, cwd=self.checkout)
        self.assertEqual(0, done.code, done.output)

    def unit_log_verdict(self, text: str) -> int:
        self.write("runs.json", "[]")
        log = self.write("unit.log", text)
        os.utime(log, (4102444800, 4102444800))
        return self.run_tool(self.checkout, "--unit-log", log, env=self.env_extra, cwd=self.checkout).code

    def test_every_summary_format_the_runners_print_counts_when_clean(self) -> None:
        modules = ("[info] Suites: completed 141, aborted 0\n[info] Tests: succeeded 1486, failed 0, canceled 0, ignored 0, pending 1\n"
                   "[info] All tests passed.\n")
        coloured = "\x1b[0m[\x1b[0m\x1b[0minfo\x1b[0m] \x1b[0mTests: succeeded 25, failed 0, canceled 0, ignored 0, pending 0\x1b[0m\x1b[0m\n"
        for text in (modules, modules * 4, coloured, "[info] Passed: Total 9, Failed 0, Errors 0, Passed 9\n", modules + coloured + "[info] Passed: Total 2, Failed 0, Errors 0, Passed 2\n"):
            with self.subTest(text=text[:60]):
                self.assertEqual(0, self.unit_log_verdict(text))

    def test_a_log_with_any_failing_summary_or_none_is_no_run(self) -> None:
        clean = "[info] Tests: succeeded 5, failed 0, canceled 0, ignored 0, pending 0\n"
        for text in ("", "[info] All tests passed.\n", clean + "[info] Tests: succeeded 1, failed 1, canceled 0, ignored 0, pending 0\n",
                     clean + "[info] Suites: completed 3, aborted 1\n", clean + "[error] Failed: Total 4, Failed 1, Errors 0, Passed 3\n",
                     clean + "[info] Passed: Total 4, Failed 0, Errors 1, Passed 3\n", clean + "[error] Failed tests:\n[error] \tASpec\n"):
            with self.subTest(text=text[-60:]):
                self.assertEqual(1, self.unit_log_verdict(text))

    def rebase_over(self, path: str, text: str, **git_env: dict[str, str]) -> str:
        """Main gains a commit writing `path`; the lane's commit is cherry-picked over it: the new head (the old one stays recorded)."""
        old = self.head
        self.git(self.checkout, "checkout", "-q", "--detach", "origin/main")
        self.write(f"repo/{path}", text)
        self.commit_tree(self.checkout, "main moves")
        self.git(self.checkout, "push", "-q", "origin", "HEAD:main")
        self.git(self.checkout, "fetch", "-q", "origin")
        self.git_dated(old, git_env.get("extra"))
        self.head = self.git(self.checkout, "rev-parse", "HEAD").strip()
        return old

    def test_a_proof_carries_over_a_rebase_across_commits_outside_its_scope(self) -> None:
        old = self.rebase_over("scripts/hooks/pre-push", "#!/bin/sh\n")
        self.write("repo/.impact", "")
        self.write("repo/.gained-reaches", "")  # what main gained reaches pl, yet it is tooling: never read
        self.record_what_if_for(old)
        done = self.check()
        self.assertEqual(0, done.code, done.output)
        self.assertIn(f"fail-before carried from {old[:12]}", done.output)
        self.assertIn(f"what-if carried from {old[:12]}", done.output)

    def git_dated(self, old: str, extra: Optional[dict[str, str]]) -> None:
        cli_harness.scratch_git(self.checkout, "cherry-pick", old, extra=extra)

    def assert_no_carry_over_main_change(self, path: str, reaches: bool) -> None:
        old = self.rebase_over(path, "object Other\n")
        self.write("repo/.impact", "")
        if reaches:
            self.write("repo/.gained-reaches", "")
        self.record_what_if_for(old)
        self.assertMissing(self.check(), "no recorded fail-before")

    def test_a_proof_does_not_carry_over_main_changes_in_the_lanes_module(self) -> None:
        self.assert_no_carry_over_main_change("web/src/main/Other.scala", reaches=False)

    def test_a_proof_does_not_carry_over_main_changes_reaching_the_lanes_countries(self) -> None:
        self.assert_no_carry_over_main_change("common/data.txt", reaches=True)

    def test_a_what_if_does_not_carry_over_main_changes_reaching_the_lanes_countries(self) -> None:
        old = self.rebase_over("common/data.txt", "x\n")
        self.write("repo/.impact", "")
        self.write("repo/.gained-reaches", "")
        self.write("proven.tsv", self.head + "\n")
        self.record_what_if_for(old)
        self.assertMissing(self.check(), "no identity-what-if verdict is recorded")

    def test_a_changed_lane_patch_is_no_carry(self) -> None:
        old = self.rebase_over("docs/note.md", "note\n")
        self.write("repo/web/src/main/Foo.scala", "object Foo2\n")
        self.git(self.checkout, "commit", "-q", "-a", "--amend", "--no-edit")
        self.head = self.git(self.checkout, "rev-parse", "HEAD").strip()
        self.assertMissing(self.check(), "no recorded fail-before")

    def test_a_unit_log_older_than_the_head_is_not_a_run_of_it(self) -> None:
        self.write("runs.json", "[]")
        log = self.write("unit.log", "[info] Passed: Total 9, Failed 0, Errors 0, Passed 9\n")
        os.utime(log, (1, 1))
        done = self.run_tool(self.checkout, "--unit-log", log, env=self.env_extra, cwd=self.checkout)
        self.assertMissing(done, "no full unit run")

    def test_a_unit_log_written_before_a_rebased_head_stands_when_the_patch_carries(self) -> None:
        old = self.head
        self.write("runs.json", "[]")
        self.rebase_over("scripts/hooks/pre-push", "#!/bin/sh\n", extra={"GIT_COMMITTER_DATE": "2099-01-01T00:00:00"})
        log = self.write("unit.log", "[info] Passed: Total 9, Failed 0, Errors 0, Passed 9\n")
        written = int(self.git(self.checkout, "log", "-1", "--format=%ct", old)) + 5
        os.utime(log, (written, written))  # after the old head, before the rebased one
        done = self.run_tool(self.checkout, "--unit-log", log, env=self.env_extra, cwd=self.checkout)
        self.assertEqual(0, done.code, done.output)

    def test_the_newest_test_commit_is_the_newest_touching_test_sources_not_a_baseline(self) -> None:
        self.write("repo/test/resources/py-quality-baseline.tsv", "row\n")
        self.commit_tree(self.checkout, "baseline only")
        done = self.check()
        self.assertEqual(0, done.code, done.output)

    def test_commit_rules_that_refuse_the_range_are_missing(self) -> None:
        self.write("repo/.rules-bad", "")
        self.assertMissing(self.check(), "Gauges: trailer missing")

    def test_gates_the_landing_check_would_refuse_are_missing_with_their_own_lines(self) -> None:
        self.write("repo/.gates-bad", "")
        done = self.check()
        self.assertMissing(done, "refuses the range")
        self.assertIn("py quality: a new function past cognitive 10", done.output)

    def test_gates_that_could_not_run_are_no_evidence(self) -> None:
        self.write("repo/.gates-slow", "")
        self.assertMissing(self.check(), "could not be checked")

    def test_the_gates_run_over_the_lanes_own_range(self) -> None:
        self.write("repo/scripts/land-precheck", "#!/bin/sh\necho \"$@\" > \"$GATES_ARGS\"\n")
        os.chmod(self.path("repo/scripts/land-precheck"), 0o755)
        self.git(self.checkout, "update-index", "--assume-unchanged", "scripts/land-precheck")  # a stand-in, no work of the lane
        self.env_extra["GATES_ARGS"] = self.path("gates-args")
        self.assertEqual(0, self.check().code)
        with open(self.path("gates-args")) as f:
            words = f.read().split()
        self.assertEqual(["--gates-only", "--base", "--head"], [words[0], words[1], words[3]])
        self.assertEqual(self.head, words[4])

    def test_uncommitted_or_untracked_work_is_missing_but_ignored_files_are_not(self) -> None:
        self.write("repo/.ignored-marker", "")
        self.assertEqual(0, self.check().code)
        self.write("repo/notes.txt", "wip\n")
        self.assertMissing(self.check(), "commit a wip checkpoint first")
        os.remove(self.path("repo/notes.txt"))
        self.write("repo/web/src/main/Foo.scala", "object Foo // edited\n")
        self.assertMissing(self.check(), "commit a wip checkpoint first")

    def test_a_running_sbt_server_is_missing(self) -> None:
        self.write("repo/.sbt-up", "")
        self.assertMissing(self.check(), "sbt server still runs")

    def test_a_branch_name_finds_its_worktree(self) -> None:
        done = self.run_tool("main", env=self.env_extra, cwd=self.checkout)
        self.assertEqual(0, done.code, done.output)

    def test_an_unknown_lane_is_a_usage_error(self) -> None:
        self.assertEqual(2, self.run_tool("no-such-lane", env=self.env_extra, cwd=self.checkout).code)

    def test_fail_before_records_a_proven_commit(self) -> None:
        disk = tool_files.InMemoryDisk()
        path = fail_before.proven_path({"KINOWO_FAIL_BEFORE_PROVEN": "/work/proven.tsv"})
        self.assertEqual(set(), fail_before.proven_commits(disk, path))
        fail_before.record_proven(disk, path, "abc123")
        fail_before.record_proven(disk, path, "def456")
        self.assertEqual({"abc123", "def456"}, fail_before.proven_commits(disk, path))
        self.assertEqual(1, fail_before.recorded(1, disk, path, "bad789"))  # a failed proof is not kept
        self.assertEqual(0, fail_before.recorded(0, disk, path, "good00"))
        self.assertEqual({"abc123", "def456", "good00"}, fail_before.proven_commits(disk, path))


if __name__ == "__main__":
    unittest.main()
