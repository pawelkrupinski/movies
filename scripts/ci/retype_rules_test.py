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


class RetypedOverDefinitionsTest(unittest.TestCase):
    """What a retype is judged by, over definitions handed in by revision: no git."""

    def commit(self):
        import commit_facts
        return commit_facts.Commit("sha", "s", {}, set())

    def table(self, at):
        return lambda rev, name: at.get((rev, name), [])

    def test_the_defining_lines_of_a_grep_are_the_ones_declaring_the_type_not_its_uses(self) -> None:
        grepped = "final class Order(x: Int)\nval o = new Order\ntype Orders = Seq[Order]\nobject Order\n"
        self.assertEqual(["final class Order(x: Int)", "object Order"], retype_rules.defining_lines(grepped, "Order"))

    def test_a_type_alias_makes_the_names_one_type_but_an_opaque_one_does_not(self) -> None:
        c = self.commit()
        alias = self.table({("sha", "New"): ["type New = Old"], ("sha", "Old"): ["trait Old"]})
        self.assertTrue(retype_rules.same_type(alias, c, "Old", "New"))
        opaque = self.table({("sha", "New"): ["opaque type New = Old"], ("sha", "Old"): ["trait Old"]})
        self.assertFalse(retype_rules.same_type(opaque, c, "Old", "New"))

    def test_a_rename_is_the_type_defined_as_old_before_and_as_new_after(self) -> None:
        c = self.commit()
        renamed = self.table({("sha", "New"): ["trait New"], (c.parent, "Old"): ["trait Old"]})
        self.assertTrue(retype_rules.same_type(renamed, c, "Old", "New"))
        both_before = self.table({("sha", "New"): ["trait New"], (c.parent, "Old"): ["trait Old"], (c.parent, "New"): ["trait New"]})
        self.assertFalse(retype_rules.same_type(both_before, c, "Old", "New"))

    def test_retyped_asks_the_proof_only_of_a_pure_rename_and_never_past_an_implicit_search(self) -> None:
        asked = []

        def provable(imports, renamed):
            asked.append((imports, renamed))
            return True
        self.assertTrue(retype_rules.retyped(["import a.Queue", "def f(q: Queue) = 1"], ["import a.Producer", "def f(q: Producer) = 1"], provable))
        self.assertEqual([(["import a.Queue", "import a.Producer"], {"Queue": "Producer"})], asked)
        asked.clear()
        self.assertFalse(retype_rules.retyped(["def f(using q: Queue) = 1"], ["def f(using q: Producer) = 1"], provable))
        self.assertFalse(retype_rules.retyped(["def f(q: Queue) = 1"], ["def f(q: Producer) = 2"], provable))
        self.assertEqual([], asked)


if __name__ == "__main__":
    unittest.main()
