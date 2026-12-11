#!/usr/bin/env python3
"""identity_landing_check_sbt.failures_in: a failed test, a failed suite no test claims, and a compile failure read from log lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_landing_check_sbt as sbt  # noqa: E402


class FailuresInTest(unittest.TestCase):
    def test_a_clean_log_has_no_failure(self) -> None:
        self.assertEqual([], sbt.failures_in(["[info] FooSpec:", "[info] - works"]))

    def test_a_failed_test_names_its_spec_and_first_detail_line(self) -> None:
        lines = ["[info] FooSpec:", "[info] - works *** FAILED ***", "[info]   1 did not equal 2 (FooSpec.scala:9)",
                 "[info] Failed tests:", "[error] Failed tests:", "[error] \tFooSpec"]
        self.assertEqual(["FooSpec\tworks\t1 did not equal 2 (FooSpec.scala:9)"], sbt.failures_in(lines))

    def test_a_compile_failure_is_one_row_with_the_first_error(self) -> None:
        lines = ["[error] /x/Foo.scala:3:1: not found: value y", "[error] (Compile / compileIncremental) Compilation failed"]
        found = sbt.failures_in(lines)
        self.assertEqual(1, len(found))
        self.assertTrue(found[0].startswith("compile\t"))


if __name__ == "__main__":
    unittest.main()
