#!/usr/bin/env python3
"""The pre-push sbt check's spec reads step (pre_push_sbt.traced_reads): the guard runs under a governor ticket over the
push's changed paths, its refusal fails the check, a tree without the guard runs nothing. Run: python3 scripts/pre_push_spec_reads_test.py"""
import os
import sys
import unittest
from typing import List, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from pre_push_hook.checks import pre_push_sbt as sbt  # noqa: E402


class StubCheck:
    """The slice of pre_push_check.Check traced_reads uses: the tree's files, the push, a command's status."""
    def __init__(self, tools: Sequence[str], status: int, changed: Optional[List[str]] = None):
        self.tools, self.status = tools, status
        self.paths = changed or ["a/src/test/scala/XSpec.scala"]
        self.ran: List[List[str]] = []

    def holds(self, test: str, path: str) -> bool:
        return path in self.tools

    def text(self, name: str) -> str:
        return "/root" if name == "root" else ""

    def changed(self) -> List[str]:
        return self.paths

    def run(self, argv: Sequence[str], out: object = None) -> int:
        self.ran.append(list(argv))
        return self.status


GUARD = "scripts/ci/spec_reads_guard.py"


class TracedReadsTest(unittest.TestCase):
    def test_the_guard_runs_under_a_ticket_over_the_changed_paths_and_its_refusal_fails_the_check(self):
        for status, refused in ((0, False), (1, True)):
            check = StubCheck([GUARD], status)
            self.assertEqual(sbt.traced_reads(check), refused)  # type: ignore[arg-type]
            argv = check.ran[0]
            self.assertEqual(argv[:6], ["/root/scripts/gov-run", "--job", "spec-reads", "--mem", "3", "--"])
            self.assertEqual(argv[-2:], [GUARD, "a/src/test/scala/XSpec.scala"])

    def test_a_tree_without_the_guard_runs_nothing(self):
        check = StubCheck([], 1)
        self.assertFalse(sbt.traced_reads(check))  # type: ignore[arg-type]
        self.assertEqual(check.ran, [])

    def test_the_sbt_check_runs_it_after_the_sbt_run_and_only_when_that_ran(self):
        import inspect
        self.assertIn("int(ran and traced_reads(c))", inspect.getsource(sbt.whole_sbt))


if __name__ == "__main__":
    unittest.main()
