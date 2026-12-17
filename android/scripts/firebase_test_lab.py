#!/usr/bin/env python3
"""Run the on-device deep-link test on a real Xiaomi/Redmi in Firebase Test Lab.

Why: the deep-link "opens app but not the film page" bug only reproduced on MIUI (which keeps the app warm with the
previous city loaded). This submits the hermetic DeepLinkInstrumentedTest to a physical Xiaomi device so we verify the
fix on real MIUI hardware, not just an AOSP emulator.

Prereqs (one-time):
  - gcloud CLI on a Python 3.10-3.14 (this tool points CLOUDSDK_PYTHON at the newest python3.14/3.13/... on the PATH
    unless you export one -- gcloud's bundled launcher rejects Python 3.9).
  - gcloud auth login && gcloud config set project <your-firebase-project>
  - gcloud services enable testing.googleapis.com toolresults.googleapis.com

Usage:
  android/scripts/firebase_test_lab.py                                  # auto-pick a Xiaomi device
  MODEL=<id> VERSION=<api> android/scripts/firebase_test_lab.py         # pin a device
  FULL=1 android/scripts/firebase_test_lab.py                           # whole androidTest suite
  WAIT=1 android/scripts/firebase_test_lab.py                           # block for the pass/fail exit code

HEADS-UP: as of 2026-06, Test Lab's ONLY Xiaomi device is `cactus` (Redmi 6A, Android 8.1 / API 27) and its capacity is
"Low" -- so a run queues for a long time and you get 2018-era MIUI, not HyperOS. For modern MIUI/HyperOS use a
real-device cloud (BrowserStack / LambdaTest / Sauce). Because of the Low capacity the run is submitted with `--async`
by default (prints the results URL and returns); WAIT=1 blocks for the verdict instead.

It was android/scripts/firebase-test.sh: a tool, not a self-test, whose name hid it from the shell gate."""
from __future__ import annotations

import os
import sys
from typing import Callable, List, MutableMapping, NoReturn, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Captured, Command, Runner, SubprocessRunner  # noqa: E402

PYTHONS = ("3.14", "3.13", "3.12", "3.11", "3.10")  # gcloud's launcher dies on 3.9
APP_APK = "app/build/outputs/apk/debug/app-debug.apk"
TEST_APK = "app/build/outputs/apk/androidTest/debug/app-debug-androidTest.apk"
XIAOMI = "--filter=brand=Xiaomi AND form=PHYSICAL"
DEEP_LINK_TEST = "class pl.kinowo.DeepLinkInstrumentedTest"


class Refused(Exception):
    """A step that cannot go on: what to print before exiting 1."""


def newest(version_list: str) -> str:
    """The highest API level of a comma list (`26,27,9` -> `27`)."""
    return max(version_list.split(","), key=lambda v: int(v) if v.isdigit() else -1)


def first_xiaomi(listing: str) -> Tuple[str, str]:
    """Test Lab's `id<TAB>versions` listing: its first model and that model's highest API level ("" when none)."""
    for line in listing.splitlines():
        model, _, versions = line.partition("\t")
        return model, newest(versions)
    return "", ""


def run_command(env: MutableMapping[str, str]) -> List[str]:
    """The gcloud command that submits the run: async unless WAIT=1, the deep-link test unless FULL=1."""
    device = f"model={env['MODEL']},version={env['VERSION']},locale=pl,orientation=portrait"
    return ["gcloud", "firebase", "test", "android", "run", *([] if env.get("WAIT") == "1" else ["--async"]),
            "--type", "instrumentation", "--app", APP_APK, "--test", TEST_APK, "--device", device, "--timeout", "5m",
            *([] if env.get("FULL") == "1" else ["--test-targets", DEEP_LINK_TEST])]


class Gcloud:
    """gcloud run from android/ (`base`): a leaf, one command a call."""

    def __init__(self, runner: Runner, env: MutableMapping[str, str], base: str) -> None:
        self.runner, self.env, self.base = runner, env, base

    def capture(self, *args: str) -> Captured:
        return self.runner.capture(Command(["gcloud", *args], self.env, cwd=self.base))

    def run(self, *args: str) -> int:
        return self.runner.run(Command(["gcloud", *args], self.env, cwd=self.base))


class Lab:
    """The steps before the submission, run from android/ (`files` reads under it)."""

    def __init__(self, runner: Runner, env: MutableMapping[str, str], files: Files, me: str,
                 on_path: Callable[[str], Optional[str]]) -> None:
        self.runner, self.env, self.files, self.me, self.on_path = runner, env, files, me, on_path
        self.gcloud = Gcloud(runner, env, files.base)

    def point_gcloud_at_a_python(self) -> None:
        if not self.env.get("CLOUDSDK_PYTHON"):
            found = next((p for p in (self.on_path(f"python{v}") for v in PYTHONS) if p), None)
            if found:
                self.env["CLOUDSDK_PYTHON"] = found
        print(f"CLOUDSDK_PYTHON={self.env.get('CLOUDSDK_PYTHON') or '<gcloud default>'}", flush=True)

    def check_gcloud(self) -> None:
        if not self.on_path("gcloud"):
            raise Refused("gcloud not installed: https://cloud.google.com/sdk/docs/install")
        if self.gcloud.capture("config", "get-value", "project").code != 0:
            raise Refused("No project set: gcloud config set project <id>")

    def build(self) -> int:
        """Gradle's exit status building both APKs."""
        print("==> Building app + test APKs", flush=True)
        return self.runner.run(Command(["./gradlew", ":app:assembleDebug", ":app:assembleDebugAndroidTest", "-q"],
                                       self.env, cwd=self.files.base))

    def check_apks(self) -> None:
        if not (self.files.is_file(APP_APK) and self.files.is_file(TEST_APK)):
            raise Refused("APKs missing after build")

    def resolve_device(self) -> None:
        if not self.env.get("MODEL"):
            print("==> Resolving a physical Xiaomi device from Test Lab", flush=True)
            listing = self.gcloud.capture("firebase", "test", "android", "models", "list", XIAOMI,
                                          "--format=value(id, supportedVersionIds.list(separator=','))").stdout
            self.env["MODEL"], self.env["VERSION"] = first_xiaomi(listing)
        if not (self.env.get("MODEL") and self.env.get("VERSION")):
            print("Could not auto-resolve a Xiaomi device. Available Xiaomi models:", flush=True)
            self.gcloud.run("firebase", "test", "android", "models", "list", XIAOMI,
                            "--format=table(id,name,supportedVersionIds)")
            raise Refused(f"Re-run with: MODEL=<id> VERSION=<api> {self.me}")
        print(f"==> Device: model={self.env['MODEL']} version={self.env['VERSION']}", flush=True)


def prepared(lab: Lab) -> int:
    """Every step before the submission: 0 when the run can be submitted, else the exit status."""
    lab.point_gcloud_at_a_python()
    try:
        lab.check_gcloud()
        built = lab.build()
        if built != 0:
            return built
        lab.check_apks()
        lab.resolve_device()
    except Refused as refused:
        print(refused, flush=True)
        return 1
    return 0


def main(argv: Sequence[str]) -> int:
    android = os.path.dirname(HERE)  # gradlew and the APK paths gcloud is given are android/'s
    env = machine.environment()  # the composition root: this process's environment, handed on to gcloud
    def on_path(program: str) -> Optional[str]:
        return machine.on_path(program, env.get("PATH", ""))

    status = prepared(Lab(SubprocessRunner(), env, Files(LocalDisk(), android), argv[0], on_path))
    return status if status else submit(run_command(env), android)


def submit(command: Sequence[str], android: str) -> NoReturn:
    machine.replace(command, cwd=android)


if __name__ == "__main__":
    sys.exit(main(sys.argv))
