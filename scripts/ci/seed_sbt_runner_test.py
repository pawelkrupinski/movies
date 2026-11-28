#!/usr/bin/env python3
"""scripts/ci/seed-sbt-runner.sh, black-box (cli_harness), against a fake `curl` that logs its arguments and copies a
fake sbt release zip, or fails with a chosen exit code (6, as the GitHub-hosted runner's DNS did in Identity model
convergence #1195). Ported from seed-sbt-runner-test.sh case for case; the same cases hold the shell tool and its
Python rewrite. Run: python3 scripts/ci/seed_sbt_runner_test.py"""
from __future__ import annotations

import hashlib
import os
import shutil
import stat
import subprocess
import sys
import unittest
import zipfile
from typing import Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

CURL = """[ -n "${STUB_FAIL:-}" ] && exit "$STUB_FAIL"
out=""; while [ $# -gt 0 ]; do [ "$1" = "-o" ] && { out="$2"; shift; }; shift; done
cp "$STUB_ZIP" "$out"
"""
URL = "https://github.com/sbt/sbt/releases/download/v2.0.10/sbt-2.0.10.zip"


def make_zip(path: str, launcher: bool) -> str:
    """A fake sbt release at `path`: sbt/bin/sbt (executable) or only sbt/conf/; its sha256."""
    with zipfile.ZipFile(path, "w") as z:
        if launcher:
            info = zipfile.ZipInfo("sbt/bin/sbt")
            info.external_attr = (stat.S_IFREG | 0o755) << 16
            z.writestr(info, "#!/usr/bin/env bash\necho fake-sbt\n")
        else:
            z.writestr(zipfile.ZipInfo("sbt/conf/sbtopts"), "")
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


class SeedSbtRunnerTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/ci/seed_sbt_runner.py", "scripts/ci/seed-sbt-runner.sh")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.script("curl", CURL)
        self.good = self.path("good.zip")
        self.good_sha = make_zip(self.good, True)
        self.empty = self.path("empty.zip")
        self.empty_sha = make_zip(self.empty, False)

    def seed(self, name: str, sha: Optional[str] = None, fail: str = "", zip_path: Optional[str] = None,
             ) -> cli_harness.Done:
        self.fakes.clear()
        github_output = self.path("github-output")
        if os.path.exists(github_output):
            os.remove(github_output)
        return self.run_tool("2.0.10", sha or self.good_sha, env={
            "STUB_ZIP": zip_path or self.good, "STUB_FAIL": fail or None, "RUNNER_TOOL_CACHE": self.path(name),
            "RUNNER_TEMP": self.path(f"temp-{name}"), "FETCH_RETRY_MAX_TIME": "1", "GITHUB_OUTPUT": github_output})

    def launcher(self, name: str) -> str:
        return self.path(name, "sbt/2.0.10/sbt/bin/sbt")

    def test_an_empty_tool_cache_is_seeded_from_the_pinned_release_through_retries(self) -> None:
        done = self.seed("cold")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("fake-sbt\n", subprocess.run([self.launcher("cold")], capture_output=True, text=True).stdout)
        curl = self.fakes.calls("curl")[0]
        self.assertIn(URL, curl)
        self.assertIn("--retry-all-errors", curl)
        self.assertEqual("zip=verified\n", self.read("github-output"))
        self.assertIn("sbt runner 2.0.10: seeded into the tool cache", done.stdout)

    def test_a_zip_restored_from_the_cache_seeds_with_no_download(self) -> None:
        os.makedirs(self.path("temp-warm/_sbt-seed"))
        shutil.copy(self.good, self.path("temp-warm/_sbt-seed/sbt-2.0.10.zip"))
        done = self.seed("warm", fail="56")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([], self.fakes.calls("curl"))
        self.assertTrue(os.path.exists(self.launcher("warm")))

    def test_a_tool_cache_that_already_holds_the_runner_downloads_nothing(self) -> None:
        self.seed("cold")
        done = self.seed("cold", fail="6")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([], self.fakes.calls("curl"))
        self.assertIn("already in the tool cache", done.stdout)

    def test_a_download_that_keeps_failing_fails_with_curls_exit_and_names_the_cause(self) -> None:
        for code, why, name in (("6", "could not resolve the host (DNS)", "dns"),
                                ("56", "the connection died while receiving", "reset")):
            with self.subTest(code):
                done = self.seed(name, fail=code)
                self.assertEqual(int(code), done.code, done.output)
                self.assertIn(f"curl exit {code}, {why}", done.stderr)
                self.assertFalse(os.path.exists(self.launcher(name)))

    def test_a_download_that_fails_its_checksum_fails_the_seed(self) -> None:
        self.assertEqual(1, self.seed("tampered", sha=self.empty_sha).code)

    def test_a_zip_with_no_launcher_fails_the_seed(self) -> None:
        done = self.seed("hollow", sha=self.empty_sha, zip_path=self.empty)
        self.assertEqual(1, done.code, done.output)
        self.assertIn("holds no runner launcher", done.stderr)


if __name__ == "__main__":
    unittest.main()
