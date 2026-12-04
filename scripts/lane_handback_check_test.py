#!/usr/bin/env python3
"""scripts/lane-handback-check, black-box, against a scratch repository (a bare origin, a checkout whose lane commit
changes production code and its test): each of the five checks fails once with everything else present (a recorded
fail-before, an identity what-if of every country published, a green testUnit run, clean commit rules, no sbt server),
and the complete lane exits 0. fail-before's own record is checked in memory."""
from __future__ import annotations

import os
import sys
import unittest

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
IMPACT = 'import os\nprint("pl,us" if os.path.exists(".impact") else "")\n'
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
        self.assertMissing(self.check(), "no commit touches a test-side file")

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

    def test_a_unit_log_older_than_the_head_is_not_a_run_of_it(self) -> None:
        self.write("runs.json", "[]")
        log = self.write("unit.log", "[info] Passed: Total 9, Failed 0, Errors 0, Passed 9\n")
        os.utime(log, (1, 1))
        done = self.run_tool(self.checkout, "--unit-log", log, env=self.env_extra, cwd=self.checkout)
        self.assertMissing(done, "no full unit run")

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
        self.env_extra["GATES_ARGS"] = self.path("gates-args")
        self.assertEqual(0, self.check().code)
        with open(self.path("gates-args")) as f:
            words = f.read().split()
        self.assertEqual(["--gates-only", "--base", "--head"], [words[0], words[1], words[3]])
        self.assertEqual(self.head, words[4])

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
