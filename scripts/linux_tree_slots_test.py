#!/usr/bin/env python3
"""linux-tree-slots.py: which slot trees exist (read through the Files seam, here in memory) and the idle one removed."""
import importlib.util
import pathlib
import sys
import unittest

sys.path.insert(0, str(pathlib.Path(__file__).with_name("lib")))
from seams.tool_files import Files  # noqa: E402

SPEC = importlib.util.spec_from_file_location("linux_tree_slots", pathlib.Path(__file__).with_name("linux-tree-slots.py"))
assert SPEC is not None and SPEC.loader is not None
slots_tool = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(slots_tool)


class LinuxTreeSlotsTest(unittest.TestCase):
    def test_a_slot_is_a_tree_with_a_lock_file_and_its_age_is_the_lock_files(self) -> None:
        clock = [100.0]
        files = Files.in_memory("/", now=lambda: clock[0])
        files.make_directories("/b/slot-0")
        files.write_text("/b/slot-0.lock", "")
        clock[0] = 200.0
        files.make_directories("/b/slot-1")  # a tree with no lock file: never a slot to remove
        files.write_text("/b/slot-2.lock", "")  # a lock file with no tree: nothing to remove
        self.assertEqual({"/b/slot-0": 100.0}, slots_tool.used_slots(files, ["/b", "/other"], 3))


if __name__ == "__main__":
    unittest.main()
