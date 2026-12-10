#!/usr/bin/env python3
"""The pure decisions of linux_tree_sync_values.py."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import linux_tree_sync_values as v  # noqa: E402


class LinuxTreeSyncValuesTest(unittest.TestCase):
    def test_a_matching_target_is_left_and_a_mismatch_is_a_link_or_a_file_copy(self) -> None:
        self.assertIs(v.Copy.SKIP, v.copy_of(True, True))
        self.assertIs(v.Copy.SKIP, v.copy_of(False, True))
        self.assertIs(v.Copy.LINK, v.copy_of(True, False))
        self.assertIs(v.Copy.FILE, v.copy_of(False, False))

    def test_a_parent_is_kept_replaced_or_made(self) -> None:
        self.assertIs(v.Parent.KEEP, v.parent_of(True, True))
        self.assertIs(v.Parent.REPLACE, v.parent_of(True, False))
        self.assertIs(v.Parent.MAKE, v.parent_of(False, False))

    def test_a_real_directory_goes_whole_and_any_other_entry_is_unlinked(self) -> None:
        self.assertIs(v.Removal.TREE, v.removal_of(True, True))
        self.assertIs(v.Removal.ENTRY, v.removal_of(False, True))
        self.assertIs(v.Removal.NONE, v.removal_of(False, False))


if __name__ == "__main__":
    unittest.main()
