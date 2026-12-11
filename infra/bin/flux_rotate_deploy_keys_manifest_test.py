#!/usr/bin/env python3
"""flux_rotate_deploy_keys.manifest_problem: the reason GitHub main's flux manifests cannot be rotated onto, if any."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import flux_rotate_deploy_keys as rotate  # noqa: E402

URL = f"url: {rotate.GIT_URL}\n"
SYNC = URL + "secretRef:\n  name: flux-git-read\n"
AUTOMATION = URL + "secretRef:\n  name: flux-git-write\n"


class ManifestProblemTest(unittest.TestCase):
    def test_manifests_on_the_url_with_their_secret_refs_are_ready(self) -> None:
        self.assertIsNone(rotate.manifest_problem(SYNC, AUTOMATION))

    def test_a_manifest_off_the_url_is_named_before_any_secret_ref(self) -> None:
        self.assertIn("automation manifest does not point", rotate.manifest_problem(SYNC, "url: other\n") or "")
        self.assertIn("gotk_sync manifest does not point", rotate.manifest_problem("name: x", AUTOMATION) or "")

    def test_a_missing_secret_ref_is_named_with_its_file(self) -> None:
        self.assertIn("flux/gotk-sync.yaml has no secretRef flux-git-read", rotate.manifest_problem(URL, AUTOMATION) or "")
        self.assertIn("automation.yaml has no secretRef flux-git-write", rotate.manifest_problem(SYNC, URL) or "")


if __name__ == "__main__":
    unittest.main()
