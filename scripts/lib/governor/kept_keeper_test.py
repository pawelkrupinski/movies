"""scripts/lib/governor/kept_keeper.py: the keeper holds on through every poll that cannot read its JVM's command line --
the shell's exec of java (Linux shows a live pid's empty command line as `[comm]`, macOS as `(comm)`) or a `ps` that
could not run -- and ends only once the JVM is gone, or its pid reads as someone else's command line.
Run: python3 scripts/lib/governor/kept_keeper_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from governor.kept_keeper import Sight, keep, sight  # noqa: E402

PATTERN = r"scripts\.IdentitySlice"
SHELL = "bash -c exec java scripts.Identity\"Slice\""
JVM = "java -Xmx6g scripts.IdentitySlice --serve /c/serve/k"


class NoSlots:
    """A gate whose slot is never free: the keeper's polls take none."""
    slot = ""

    def take_if_free(self) -> bool:
        return False


class Polls:
    """The JVM's command line as each poll reads it, in order; the JVM gone once they run out."""

    def __init__(self, lines: List[str]) -> None:
        self.lines, self.read = lines, 0

    def alive(self, _pid: int) -> bool:
        return self.read < len(self.lines)

    def args_of(self, _pid: int) -> str:
        self.read += 1
        return self.lines[self.read - 1]


def kept_for(lines: List[str]) -> int:
    """How many polls the keeper held on for over `lines` (all of them: it outlived none of the JVM's life)."""
    polls = Polls(lines)
    keep(NoSlots(), 42, PATTERN, lambda _text: None, 0.0, sleep=lambda _s: None, alive=polls.alive,
         args_of=polls.args_of)
    return polls.read


class SightTest(unittest.TestCase):
    def test_a_command_line_is_the_jvm_another_process_or_unreadable(self) -> None:
        self.assertEqual([Sight.THE_JVM, Sight.ANOTHER, Sight.ANOTHER, Sight.UNREADABLE, Sight.UNREADABLE,
                          Sight.UNREADABLE],
                         [sight(line, PATTERN) for line in
                          (JVM, SHELL, "[java] <defunct>", "[java]", "(java)", "")])


class KeepTest(unittest.TestCase):
    def test_the_jvms_exec_read_as_no_command_line_is_no_end(self) -> None:
        # 2026-12-10 (and 11-28, 11-29): a poll landing inside the exec read the live pid's command line as `[perl]`,
        # after the shell had already matched, and the keeper ended while its JVM ran on
        self.assertEqual(5, kept_for([JVM, "[java]", "(java)", "", JVM]))

    def test_a_shell_still_starting_its_jvm_is_waited_out(self) -> None:
        self.assertEqual(4, kept_for([SHELL, "", SHELL, JVM]))

    def test_the_pid_turned_someone_elses_ends_the_keeper(self) -> None:
        self.assertEqual(3, kept_for([JVM, "[java]", "sleep 30", JVM]))

    def test_a_dead_unreaped_jvm_ends_the_keeper(self) -> None:
        self.assertEqual(2, kept_for([JVM, "[java] <defunct>", JVM]))


if __name__ == "__main__":
    unittest.main()
