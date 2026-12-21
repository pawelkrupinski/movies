#!/usr/bin/env python3
"""scripts/ios_release.py's SDK floor: which `xcrun --show-sdk-version` answers are refused."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ios_release  # noqa: E402


class SdkRefusalTest(unittest.TestCase):
    def test_a_failed_xcrun_means_no_sdk(self) -> None:
        self.assertEqual("no iOS SDK found — is full Xcode selected?", ios_release.sdk_refusal(1, ""))

    def test_an_sdk_older_than_the_floor_is_refused_naming_both(self) -> None:
        said = ios_release.sdk_refusal(0, "26.0\n")
        self.assertIn(f"iOS SDK 26.0 is older than {ios_release.MIN_IOS_SDK}", said or "")

    def test_the_floor_itself_and_newer_pass_with_versions_compared_numerically(self) -> None:
        self.assertIsNone(ios_release.sdk_refusal(0, ios_release.MIN_IOS_SDK))
        self.assertIsNone(ios_release.sdk_refusal(0, "99.10"))


if __name__ == "__main__":
    unittest.main()
