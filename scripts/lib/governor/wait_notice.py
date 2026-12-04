"""A WAIT THAT SPEAKS: while a blocking call (a governor ticket, a lock) runs, a line every N seconds says what it waits
for and for how long, so a long wait is never silence (2026-12-04: a pre-push dry run sat 1200 s in its sbt step with no
output, then was ended as a no-progress stall; the wait was the governor's, by design, and nothing said so)."""
from __future__ import annotations

import threading
import time
from types import TracebackType
from typing import Callable, Optional, Type


class WaitNotice:
    """`with WaitNotice(say, "a governor ticket for sbt-warm", 30, hint): blocking()`: `say(line)` every `every` seconds."""

    def __init__(self, say: Callable[[str], None], what: str, every: float, hint: str = "",
                 clock: Callable[[], float] = time.monotonic) -> None:
        self.say, self.what, self.every, self.hint, self.clock = say, what, every, hint, clock
        self.ended = threading.Event()
        self.started = 0.0
        self.thread = threading.Thread(target=self.speak, daemon=True)

    def waited(self) -> int:
        return int(self.clock() - self.started)

    def speak(self) -> None:
        while not self.ended.wait(self.every):
            self.say(f"still waiting for {self.what}: {self.waited()}s so far{('; ' + self.hint) if self.hint else ''}")

    def __enter__(self) -> "WaitNotice":
        self.started = self.clock()
        self.thread.start()
        return self

    def __exit__(self, kind: Optional[Type[BaseException]], value: Optional[BaseException],
                 trace: Optional[TracebackType]) -> None:
        self.ended.set()
        self.thread.join()
