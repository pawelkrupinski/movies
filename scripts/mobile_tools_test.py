#!/usr/bin/env python3
"""The scripts over the shared checkouts on the laptop, against stand-ins: scripts/mobile-tools and the names over it
(mobile-tools), runDevPanel.sh (devpanel). What each passes on, and that each says so and exits 2 where there is no
checkout (CI has none).

    python3 scripts/mobile_tools_test.py
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

REPO = cli_harness.ROOT
SAYS_ITS_CALL = '''import os, sys
print(os.environ["MOBILE_TOOLS_PRODUCT"], os.getcwd(), *sys.argv[1:], sep="|")
'''


class MobileToolsTest(cli_harness.ToolCase):
    def called(self, tool: str, *arguments: str, root: str) -> cli_harness.Done:
        return self.run_tool(*arguments, env={"MOBILE_TOOLS_ROOT": root}, cwd=self.work, tool=os.path.join(REPO, tool))

    def stand_in(self) -> str:
        self.write("shared/tools/mobile_tools/__init__.py", "")
        self.write("shared/tools/mobile_tools/__main__.py", SAYS_ITS_CALL)
        return self.path("shared")

    def test_without_a_checkout_each_says_where_it_looked_and_exits_2(self) -> None:
        missing = self.path("nowhere")
        for tool in ("scripts/mobile-tools-root.sh", "scripts/mobile-tools", "scripts/ios-compile-check.sh",
                     "scripts/ios-simulators"):
            done = self.called(tool, root=missing)
            self.assertEqual((2, "", f"no shared mobile tools under {missing} -- clone pawelkrupinski/mobile-tools there or set "
                                     "MOBILE_TOOLS_ROOT\n"), (done.code, done.stdout, done.stderr), tool)

    def panel(self, **env: str) -> cli_harness.Done:
        return self.run_tool("--no-open", env=env, cwd=self.work, tool=os.path.join(REPO, "runDevPanel.sh"))

    def test_without_a_panel_checkout_it_says_where_it_looked_and_exits_2(self) -> None:
        missing = self.path("nowhere")
        done = self.panel(DEVPANEL_HOME=missing)
        self.assertEqual((2, "", f"no shared DevPanel under {missing} -- clone pawelkrupinski/devpanel there or set "
                                 "DEVPANEL_HOME\n"), (done.code, done.stdout, done.stderr))

    def test_the_panel_is_built_from_this_repositorys_config(self) -> None:
        self.write("panel/build.sh", 'echo "panel|$*"\n')
        self.write("home/projects/devpanel/build.sh", 'echo "home panel|$*"\n')
        for env, said in (({"DEVPANEL_HOME": self.path("panel")}, "panel"),
                          ({"DEVPANEL_HOME": "", "HOME": self.path("home")}, "home panel")):
            done = self.panel(**env)
            self.assertEqual((0, f"{said}|{REPO}/tools/devpanel/devpanel.json --no-open\n"), (done.code, done.stdout),
                             done.output)

    def test_each_name_runs_its_command_for_this_repository_where_the_caller_stands(self) -> None:
        if subprocess.run(["python3", "-c", "import tomllib"], stderr=subprocess.DEVNULL, check=False).returncode != 0:
            self.skipTest("python3 is older than 3.11: the shared tools cannot run here")
        root, here = self.stand_in(), os.path.realpath(self.work)
        for tool, command in (("scripts/ios-compile-check.sh", "compile-check"), ("scripts/ios-simulators", "simulators")):
            done = self.called(tool, "a b", "--c", root=root)
            self.assertEqual((0, f"{REPO}|{here}|{command}|a b|--c\n"), (done.code, done.stdout), done.output)


if __name__ == "__main__":
    unittest.main()
