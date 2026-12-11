#!/usr/bin/env python3
"""scripts/ci/retype_rules.py: the code lines of a diff, read without git."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import retype_rules  # noqa: E402

DIFF = """diff --git a/A.scala b/A.scala
--- a/A.scala
+++ b/A.scala
@@ -3,3 +3,3 @@
-  // old note
-  def f(q: Queue): Unit = ()
+  def f(q: Producer): Unit = ()
+
+  /* new note */
+   * more note
"""


class DiffCodeLinesTest(unittest.TestCase):
    def test_removed_and_added_lines_are_stripped_and_blank_and_comment_lines_dropped(self) -> None:
        self.assertEqual((["def f(q: Queue): Unit = ()"], ["def f(q: Producer): Unit = ()"]), retype_rules.diff_code_lines(DIFF))

    def test_a_diff_with_no_change_has_no_lines(self) -> None:
        self.assertEqual(([], []), retype_rules.diff_code_lines(""))


if __name__ == "__main__":
    unittest.main()
