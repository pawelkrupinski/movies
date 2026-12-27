"""What the store image picker does to this Mac: runs programs, keeps the files, the clock and the capture's lock, and
opens the page. The picker decides; this is the one object it acts through, a recording one in its tests."""
from __future__ import annotations

from dataclasses import dataclass
from typing import Mapping, Sequence, Tuple

from processes import machine
from seams.tool_clock import Clock, SystemClock
from seams.tool_files import Files
from seams.tool_locks import KernelLockFiles, Locks
from tool_process import Command, Runner, SubprocessRunner


@dataclass(frozen=True)
class Machine:
    """What the picker does to the machine, one effect a call."""
    env: Mapping[str, str]
    repository: str
    files: Files
    runner: Runner
    clock: Clock
    locks: Locks

    @staticmethod
    def here(env: Mapping[str, str], repository: str, lock_directory: str) -> "Machine":
        return Machine(env, repository, Files.here(), SubprocessRunner(), SystemClock(),
                       Locks(KernelLockFiles.at(lock_directory)))

    def run(self, argv: Sequence[str], cwd: str = "", **more: str) -> int:
        return self.runner.run(Command(list(argv), {**self.env, **more}, cwd=cwd or self.repository, closed_stdin=True))

    def answer(self, argv: Sequence[str]) -> Tuple[int, str]:
        done = self.runner.capture(Command(list(argv), self.env, cwd=self.repository))
        return done.code, done.stdout.strip() or done.stderr.strip()

    def date(self, form: str) -> str:
        return machine.local_text(form, self.clock.wall())

    def show(self, address: str) -> None:
        """The page opened, and a notification: a scheduled run ends at night."""
        self.run(["osascript", "-e", 'display notification "Pick the new App Store and Google Play images" '
                                     'with title "Store images are ready"'])
        self.run(["open", address])
