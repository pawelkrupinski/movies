#!/usr/bin/env python3
# Purpose: devpanel.json through the shared panel's parser and runner against its scripted Host; needs mobile-tools, so by hand
"""This repository's DevPanel config, run by mobile-tools' own code: each button ends in the command it ran here before
the panel was shared. No phone is touched.

    python3 -B tools/devpanel/panel_test.py
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path
from typing import List

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
FOUND = subprocess.run([str(REPO / "scripts/mobile-tools-root.sh")], stdout=subprocess.PIPE, text=True, check=False)
if FOUND.returncode != 0:
    sys.exit(FOUND.returncode)
sys.path.insert(0, FOUND.stdout.strip() + "/devpanel/tests")

from support import (IPHONE_17, STAND_IN_ADB, UNLOCKED, ScriptedHost, adb, captured_output, context,  # noqa: E402
                     devicectl, fixture)
import config  # noqa: E402  (support puts the panel's scripts on the path)
import devpanel  # noqa: E402

CONFIG = config.load(HERE / "devpanel.json")
WORKTREE = Path("/wt")


def pressed(host: ScriptedHost, button: str) -> ScriptedHost:
    captured_output(lambda: devpanel.run_button(context(host, WORKTREE, HERE, DEVPANEL_ADB=STAND_IN_ADB), CONFIG, button, ""))
    return host


class PanelTest(unittest.TestCase):
    def test_android_is_signed_from_the_vault_for_the_attached_phone(self) -> None:
        self.assertEqual((WORKTREE / "android", ["/wt/scripts/android-signed", "./gradlew", "runOnDevice", "-Pserial=SER"]),
                         pressed(ScriptedHost(adb("SER device")), "deploy-android").execed)

    def test_ios_builds_kinowo_for_the_cabled_phone_and_may_register_it(self) -> None:
        devices = devicectl(fixture("devicectl-list-devices.json"), [UNLOCKED])
        [build] = pressed(ScriptedHost(devices), "deploy-ios").ran
        self.assertEqual(["xcodebuild", "-project", "/wt/ios/Kinowo.xcodeproj", "-scheme", "Kinowo", "-configuration", "Debug",
                          "-destination", f"id={IPHONE_17}", "-derivedDataPath", "/wt/ios/build/devpanel",
                          "-allowProvisioningUpdates", "-allowProvisioningDeviceRegistration", "build"], build)

    def test_the_web_server_starts_with_the_sign_in_keys_on_a_freed_port(self) -> None:
        host = pressed(ScriptedHost(lambda cmd: (1, "")), "run-web")
        self.assertEqual((WORKTREE, ["secrets", "run", "movies", "GOOGLE_CLIENT_ID", "GOOGLE_CLIENT_SECRET",
                                     "FACEBOOK_APP_ID", "FACEBOOK_APP_SECRET", "--", "./scripts/review-server"]), host.execed)
        self.assertEqual([self.listeners()], host.captured)

    def test_kill_web_only_frees_the_port(self) -> None:
        host = pressed(ScriptedHost(lambda cmd: (1, "")), "kill-web")
        self.assertEqual(([self.listeners()], None, []), (host.captured, host.execed, host.ran))

    def listeners(self) -> List[str]:
        return ["lsof", "-ti", "tcp:9000", "-sTCP:LISTEN"]


if __name__ == "__main__":
    unittest.main()
