"""publish_android_release.py's cases, on a fake disk and a recording upsert."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import publish_android_release as par  # noqa: E402

ENV = {"RUNNER_TEMP": "/tmp/r", "GITHUB_WORKSPACE": "/ws", "NOTES": "the notes"}
APK, AAB = "app/release.apk", "app/release.aab"


class PublishTest(unittest.TestCase):
    def publish(self, present: List[str], *argv: str, status: int = 0):
        copies, runs, said = [], [], []
        code = par.publish(list(argv), ENV, lambda path: path in present, lambda a, b: copies.append((a, b)),
                           lambda command: runs.append(command) or status, said.append)
        return code, copies, runs, said

    def test_both_artifacts_are_staged_and_upserted(self) -> None:
        code, copies, runs, _ = self.publish([APK, AAB], "android-latest", "Title", f"{APK}=kinowo.apk", f"{AAB}=kinowo.aab")
        self.assertEqual(0, code)
        self.assertEqual([(APK, "/tmp/r/kinowo.apk"), (AAB, "/tmp/r/kinowo.aab")], copies)
        self.assertEqual([["/ws/scripts/ci/publish-rolling-release.sh", "android-latest", "Title", "the notes",
                           "/tmp/r/kinowo.apk", "/tmp/r/kinowo.aab"]], runs)

    def test_an_unsigned_apk_fails_loudly_and_publishes_nothing(self) -> None:
        code, copies, runs, said = self.publish([AAB], "t", "T", f"{APK}=kinowo.apk", f"{AAB}=kinowo.aab")
        self.assertEqual((1, [], []), (code, copies, runs))
        self.assertEqual(["::error::Signed app/release.apk not found — set KINOWO_RELEASE_KEYSTORE_BASE64 "
                          "(+ store/key secrets); unsigned builds won't install."], said)

    def test_a_missing_bundle_names_its_step(self) -> None:
        code, _, runs, said = self.publish([APK], "t", "T", f"{APK}=kinowo.apk", f"{AAB}=kinowo.aab")
        self.assertEqual((1, []), (code, runs))
        self.assertIn("the bundleRelease step should have produced it.", said[0])

    def test_the_upserts_status_is_the_steps(self) -> None:
        self.assertEqual(7, self.publish([APK], "t", "T", f"{APK}=kinowo.apk", status=7)[0])


if __name__ == "__main__":
    unittest.main()
