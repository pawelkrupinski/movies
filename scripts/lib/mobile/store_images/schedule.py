"""The store-image picker's SCHEDULE (scripts/store_images.py): a launchd agent of this Mac, because shooting needs its
simulators and emulator. launchd has no "every two weeks", and a night the Mac slept through would be lost, so the agent
runs `due` every night and `due` does nothing until two weeks have passed."""
from __future__ import annotations

import os
import plistlib
from typing import Callable, Mapping, Sequence

from seams.tool_files import Files

LABEL = "pl.kinowo.store-images"
HOUR = 3


def plist(tool: str, path: str, log: str) -> bytes:
    """The agent: `tool due` nightly, with the installing shell's PATH (launchd's own finds no adb, git or python3)."""
    return plistlib.dumps({
        "Label": LABEL, "ProgramArguments": ["/bin/sh", tool, "due"], "EnvironmentVariables": {"PATH": path},
        "StartCalendarInterval": {"Hour": HOUR, "Minute": 0}, "ProcessType": "Background",
        "StandardOutPath": log, "StandardErrorPath": log})


class Schedule:
    def __init__(self, files: Files, run: Callable[[Sequence[str]], int], env: Mapping[str, str], tool: str) -> None:
        self.files, self.run, self.env, self.tool = files, run, env, tool
        home = env.get("HOME", "")
        self.agent = os.path.join(home, "Library/LaunchAgents", f"{LABEL}.plist")
        self.log = os.path.join(home, "Library/Logs/kinowo-store-images.log")
        self.domain = f"gui/{os.getuid()}"

    def install(self) -> int:
        self.files.make_directories(os.path.dirname(self.agent))
        self.files.write_bytes(self.agent, plist(self.tool, self.env.get("PATH", ""), self.log))
        self.run(["launchctl", "bootout", f"{self.domain}/{LABEL}"])  # an earlier copy; none is fine
        return self.run(["launchctl", "bootstrap", self.domain, self.agent])

    def remove(self) -> int:
        self.run(["launchctl", "bootout", f"{self.domain}/{LABEL}"])
        self.files.remove(self.agent)
        return 0
