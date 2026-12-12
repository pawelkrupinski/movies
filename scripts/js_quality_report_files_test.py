#!/usr/bin/env python3
"""scripts/js-quality-report's disk reads over an in-memory checkout: the lock key of the manifests and the --root
directory check (the whole tool is black-box in js_quality_report_test.py). Run: python3 scripts/js_quality_report_files_test.py"""
from __future__ import annotations

import hashlib
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import js_quality_report  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class JsQualityReportFilesTest(unittest.TestCase):
    def test_the_lock_key_is_the_git_blob_hash_of_the_manifests_in_order_read_from_the_given_files(self) -> None:
        files = Files.in_memory("/")
        files.write_text(os.path.join(js_quality_report.TOOLS, "package.json"), "{}\n")
        files.write_text(os.path.join(js_quality_report.TOOLS, "package-lock.json"), "{lock}\n")
        data = b"{}\n{lock}\n"
        expected = hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest()[:16]
        self.assertEqual(expected, js_quality_report.lock_key(files))

    def test_a_root_must_be_a_directory(self) -> None:
        files = Files.in_memory("/")
        files.write_text("/a/file.txt", "x")
        self.assertEqual("/a", js_quality_report.directory(files, "/a"))
        for bad in ("/none", "/a/file.txt"):
            with self.assertRaises(js_quality_report.Refused) as caught:
                js_quality_report.directory(files, bad)
            self.assertEqual((1, f"js-quality-report: no directory {bad}"), (caught.exception.status, caught.exception.line))


if __name__ == "__main__":
    unittest.main()
