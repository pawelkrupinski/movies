#!/usr/bin/env python3
"""tools/devpanel/devpanel.json against this repository alone: what its buttons name exists here. The panel's own behaviour
is tested in pawelkrupinski/devpanel, and this config through it by tools/devpanel/panel_test.py (by hand: CI has no
checkout of it).

    python3 scripts/devpanel_config_test.py
"""
from __future__ import annotations

import json
import os
import unittest
from typing import Any, Dict, List

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FOLDER = os.path.join(REPO, "tools", "devpanel")


def read(path: str) -> str:
    with open(os.path.join(REPO, path), encoding="utf-8") as handle:
        return handle.read()


PANEL: Dict[str, Any] = json.loads(read("tools/devpanel/devpanel.json"))
ACTIONS: Dict[str, Dict[str, Any]] = {button["id"]: button["action"] for button in PANEL["buttons"]}


class DevPanelConfigTest(unittest.TestCase):
    def test_the_buttons_act_on_this_repository(self) -> None:
        self.assertEqual(REPO, os.path.normpath(os.path.join(FOLDER, PANEL["repo_root"])))
        self.assertEqual(["deploy-android", "deploy-ios", "run-web", "kill-web"], list(ACTIONS))

    def test_every_script_a_button_runs_is_here(self) -> None:
        words: List[str] = [word.replace("{repo}", ".") for action in ACTIONS.values() for word in action.get("command", [])]
        scripts = [word for word in words if word.startswith("./scripts/")]
        self.assertEqual(["./scripts/android-signed", "./scripts/review-server"], scripts)
        for script in scripts:
            self.assertTrue(os.access(os.path.join(REPO, script), os.X_OK), script)

    def test_the_android_task_and_its_serial_are_gradles(self) -> None:
        android = ACTIONS["deploy-android"]
        tasks = read("android/app/device-tasks.gradle.kts")
        self.assertIn(android["command"][-1], tasks)
        self.assertIn('"serial"', tasks)
        self.assertEqual("-Pserial={serial}", android["serial_arg"])

    def test_the_ios_project_holds_the_scheme(self) -> None:
        ios = ACTIONS["deploy-ios"]
        self.assertIn(ios["scheme"], read(ios["project"] + "/project.pbxproj"))


if __name__ == "__main__":
    unittest.main()
