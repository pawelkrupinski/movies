#!/usr/bin/env python3
"""The pure steps of scripts/identity_capture.py's classpath: where IdentityCapture.class must be."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_capture as c  # noqa: E402


class CaptureClassTest(unittest.TestCase):
    def test_the_class_file_is_under_the_first_test_classes_entry(self) -> None:
        cp = "/x/a.jar:/r/worker/target/scala-3/test-classes:/r/worker/target/scala-3b/test-classes"
        self.assertEqual("/r/worker/target/scala-3/test-classes/scripts/IdentityCapture.class", c.capture_class_file(cp))

    def test_a_classpath_without_test_classes_has_no_file_to_find(self) -> None:
        self.assertEqual("", c.capture_class_file("/x/a.jar"))
        self.assertEqual("", c.capture_class_file(""))


if __name__ == "__main__":
    unittest.main()
