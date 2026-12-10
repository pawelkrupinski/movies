"""The pure decisions of identity_trees_values.py."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from identity_tooling.cache import identity_trees_values as v  # noqa: E402


class TreesValuesTest(unittest.TestCase):
    def test_a_missing_source_is_said_and_an_identical_target_left(self) -> None:
        self.assertIs(v.Drop.MISSING, v.drop_of(False, True))
        self.assertIs(v.Drop.UNCHANGED, v.drop_of(True, True))
        self.assertIs(v.Drop.COPY, v.drop_of(True, False))

    def test_only_an_existing_file_differing_from_the_seed_is_touched(self) -> None:
        self.assertTrue(v.needs_touch(True, False))
        self.assertFalse(v.needs_touch(True, True))
        self.assertFalse(v.needs_touch(False, False))

    def test_a_classpath_is_kept_only_for_identical_sources_from_another_seed_and_not_empty(self) -> None:
        self.assertTrue(v.classpath_kept(0, False, "x"))
        self.assertFalse(v.classpath_kept(None, False, "x"))
        self.assertFalse(v.classpath_kept(2, False, "x"))
        self.assertFalse(v.classpath_kept(0, True, "x"))
        self.assertFalse(v.classpath_kept(0, False, ""))

    def test_the_build_targets_hold_the_project_each_sorted_module_and_the_root(self) -> None:
        self.assertEqual(["project/target", "a/target", "b/target", "target"],
                         list(v.build_targets(["/p/b/src", "/p/a/src"])))


if __name__ == "__main__":
    unittest.main()
