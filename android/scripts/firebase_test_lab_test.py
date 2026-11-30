#!/usr/bin/env python3
"""android/scripts/firebase_test_lab.py, black-box, over a scratch copy of its layout with a fake gcloud and gradlew, so it
runs in a second with no SDK, no Google account and no Firebase project: the gcloud command it hands the run to by
default, for the whole suite (FULL=1) and blocking (WAIT=1), the Xiaomi device it picks from Test Lab's model list, the
Python it points gcloud at, and each refusal (no gcloud, no project, no APKs, no device). Ported from
firebase-test-test.sh; every case but the empty model list held the shell tool it replaced (android/scripts/firebase-test.sh,
a tool named as a self-test, so the shell gate never held it) as well -- that one, under `set -e`, exited silently on
the empty `read` instead of listing the models."""
from __future__ import annotations

import os
import shutil
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from harness import cli_harness  # noqa: E402

TOOL = cli_harness.tool_path("android/scripts/firebase_test_lab.py")
APP_APK = "app/build/outputs/apk/debug/app-debug.apk"
TEST_APK = "app/build/outputs/apk/androidTest/debug/app-debug-androidTest.apk"
# gcloud: no project when FAKE_NO_PROJECT is set; Test Lab's model list is FAKE_MODELS; a run is accepted
GCLOUD = '''if argv[:3] == ["config", "get-value", "project"]:
    exit(1 if env.get("FAKE_NO_PROJECT") else 0)
if argv[:5] == ["firebase", "test", "android", "models", "list"]:
    out(env.get("FAKE_MODELS", ""), end="")
exit(0)
'''
SYSTEM = ("bash", "sh", "dirname", "head", "awk")
DEEP_LINK_RUN = ["firebase", "test", "android", "run", "--async", "--type", "instrumentation", "--app", APP_APK,
                 "--test", TEST_APK, "--device", "model=cactus,version=27,locale=pl,orientation=portrait", "--timeout",
                 "5m", "--test-targets", "class pl.kinowo.DeepLinkInstrumentedTest"]


class FirebaseTestLabTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        relative = os.path.relpath(TOOL, cli_harness.ROOT)
        os.makedirs(self.path("layout", os.path.dirname(relative)))
        shutil.copy2(TOOL, self.path("layout", relative))
        shutil.copytree(os.path.join(cli_harness.ROOT, "scripts/lib"), self.path("layout/scripts/lib"),
                        ignore=shutil.ignore_patterns("__pycache__"))
        self.tool = self.path("layout", relative)
        for apk in (APP_APK, TEST_APK):
            self.write(f"layout/android/{apk}", "")
        os.chmod(self.write("layout/android/gradlew", "#!/bin/sh\nexit 0\n"), 0o755)
        self.fakes.program("gcloud", GCLOUD)
        os.symlink(sys.executable, os.path.join(self.fakes.bin, "python3"))
        os.makedirs(self.path("system"))
        for program in SYSTEM:  # the system's tools the shell tool ran, and no Python of the system's own
            os.symlink(shutil.which(program) or program, self.path("system", program))

    def lab(self, **env: str) -> cli_harness.Done:
        """The tool on a PATH of the fakes and a few system tools (no other Python), a device pinned unless unset."""
        pinned = {"MODEL": "cactus", "VERSION": "27", "CLOUDSDK_PYTHON": "/opt/python3.12"}
        return self.run_tool(tool=self.tool, env={"PATH": self.path("system"), **pinned, **env})

    def submitted(self) -> List[List[str]]:
        return [argv for argv in self.fakes.calls("gcloud") if argv[:4] == ["firebase", "test", "android", "run"]]

    def test_the_default_run_is_async_and_targets_the_deep_link_test(self) -> None:
        done = self.lab()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([DEEP_LINK_RUN], self.submitted())
        self.assertEqual(["CLOUDSDK_PYTHON=/opt/python3.12", "==> Building app + test APKs",
                          "==> Device: model=cactus version=27"], done.stdout.splitlines())

    def test_full_runs_the_whole_android_test_suite(self) -> None:
        done = self.lab(FULL="1")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([DEEP_LINK_RUN[:-2]], self.submitted())

    def test_wait_blocks_for_the_verdict(self) -> None:
        done = self.lab(WAIT="1")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([[a for a in DEEP_LINK_RUN if a != "--async"]], self.submitted())

    def test_with_no_device_pinned_the_first_xiaomi_and_its_highest_api_are_picked(self) -> None:
        done = self.lab(MODEL="", VERSION="", FAKE_MODELS="cactus\t26,27,9\nother\t30\n")
        self.assertEqual(0, done.code, done.output)
        self.assertIn("==> Resolving a physical Xiaomi device from Test Lab", done.stdout)
        self.assertIn(["firebase", "test", "android", "models", "list", "--filter=brand=Xiaomi AND form=PHYSICAL",
                       "--format=value(id, supportedVersionIds.list(separator=','))"], self.fakes.calls("gcloud"))
        self.assertEqual("model=cactus,version=27,locale=pl,orientation=portrait",
                         self.submitted()[0][self.submitted()[0].index("--device") + 1])

    def test_a_model_pinned_without_its_version_is_refused_with_the_models_listed(self) -> None:
        done = self.lab(VERSION="")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual("Could not auto-resolve a Xiaomi device. Available Xiaomi models:", done.stdout.splitlines()[-2])
        self.assertEqual(f"Re-run with: MODEL=<id> VERSION=<api> {self.tool}", done.stdout.splitlines()[-1])
        self.assertIn("--format=table(id,name,supportedVersionIds)", self.fakes.calls("gcloud")[-1])
        self.assertEqual([], self.submitted())

    def test_no_xiaomi_device_in_test_lab_is_refused_with_the_models_listed(self) -> None:
        done = self.lab(MODEL="", VERSION="")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(f"Re-run with: MODEL=<id> VERSION=<api> {self.tool}", done.stdout.splitlines()[-1])
        self.assertEqual([], self.submitted())

    def test_the_newest_python_on_the_path_is_given_to_gcloud(self) -> None:
        for version in ("3.11", "3.13"):
            os.symlink(sys.executable, os.path.join(self.fakes.bin, f"python{version}"))
        done = self.lab(CLOUDSDK_PYTHON="")
        self.assertEqual(f"CLOUDSDK_PYTHON={self.fakes.bin}/python3.13", done.stdout.splitlines()[0], done.output)

    def test_without_a_python_gcloud_takes_its_default(self) -> None:
        done = self.lab(CLOUDSDK_PYTHON="")
        self.assertEqual("CLOUDSDK_PYTHON=<gcloud default>", done.stdout.splitlines()[0], done.output)

    def test_no_gcloud_no_project_and_no_apks_are_refused(self) -> None:
        os.remove(os.path.join(self.fakes.bin, "gcloud"))
        done = self.lab()
        self.assertEqual((1, "gcloud not installed: https://cloud.google.com/sdk/docs/install"),
                         (done.code, done.stdout.splitlines()[-1]))
        self.fakes.program("gcloud", GCLOUD)
        done = self.lab(FAKE_NO_PROJECT="1")
        self.assertEqual((1, "No project set: gcloud config set project <id>"), (done.code, done.stdout.splitlines()[-1]))
        os.remove(self.path("layout/android", TEST_APK))
        done = self.lab()
        self.assertEqual((1, "APKs missing after build"), (done.code, done.stdout.splitlines()[-1]))
        self.assertEqual([], self.submitted())


if __name__ == "__main__":
    unittest.main()
