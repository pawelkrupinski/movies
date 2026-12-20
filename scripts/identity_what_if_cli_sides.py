"""THE KEPT WHOLE SIDES (scripts/identity_what_if_cli.py): a commit's every family resolved at a snapshot -- takes,
families, prod, final -- kept under `<cache>/what-if/<cc>/<sha>-<tools hash>-<live|offline>-mirror<generation>/<snapshot>/`
and resolved only when it is not. ONE PRODUCER: a run takes `<dir>.lock` (mkdir, a pid file in it; a dead holder's
lock broken) before it resolves into a `.part` of its own, renamed whole into <dir>; a run finding the lock held waits
and then reads the side the holder kept. A side whose live asks failed past KINOWO_WHAT_IF_MAX_FAILED_ASKS is a HARNESS
ERROR and is not kept."""
from __future__ import annotations

import datetime
import os
import random
from typing import List

from identity_what_if_cli_context import Context, Exit, alive
from processes import machine  # scripts/lib, on the path the context put it on
from identity_what_if_cli_resolve import Resolver
from identity_what_if_cli_sides_values import LockStep, freshest, is_complete, lock_step, matched


class SideKey:
    """What a kept side is keyed by besides the commit: the tool files' hash, the answers and the mirror generation."""

    def __init__(self, tools_hash: str, side_answers: str) -> None:
        self.tools_hash, self.side_answers = tools_hash, side_answers
        self.mirror_gen = ""


class Sides:
    def __init__(self, ctx: Context, resolver: Resolver, key: SideKey, answer_args: List[str]) -> None:
        self.ctx, self.resolver, self.key, self.answer_args = ctx, resolver, key, answer_args
        self.final = ctx.o.final
        self.max_failed = int(ctx.knob("KINOWO_WHAT_IF_MAX_FAILED_ASKS", "25"))
        self.lock_wait = int(ctx.knob("KINOWO_WHAT_IF_SIDE_LOCK_WAIT_SECONDS", "3600"))
        self.lock_poll = float(ctx.knob("KINOWO_WHAT_IF_SIDE_LOCK_POLL_SECONDS", "2"))

    def root(self, cc: str, sha: str) -> str:
        k = self.key
        return os.path.join(self.ctx.cache, "what-if", cc, f"{sha}-{k.tools_hash}-{k.side_answers}-mirror{k.mirror_gen}")

    def cached_at(self, cc: str, sha: str) -> str:
        """The newest snapshot moment `sha` was already resolved at for `cc` within --max-age hours, else ""."""
        now = datetime.datetime.fromtimestamp(machine.wall(), datetime.timezone.utc)
        window = datetime.timedelta(hours=float(self.ctx.o.max_age))
        root = self.root(cc, sha)
        return freshest({name: self.names(os.path.join(root, name)) for name in self.names(root)}, self.final, now, window)

    def complete(self, directory: str) -> bool:
        return is_complete(self.names(directory), self.final)

    def whole(self, sha: str, cc: str, snapshot: str) -> str:
        """The directory of `sha`'s every family resolved at `snapshot`, resolved here only when it is not kept;
        exit 2 when it cannot be."""
        directory = os.path.join(self.root(cc, sha), snapshot)
        if not self.complete(directory):
            self.lock(directory)
            try:
                if self.complete(directory):
                    self.ctx.log(f"{cc}: reading {sha[:12]}'s side at {snapshot} another what-if just resolved")
                else:
                    self.produce(sha, cc, snapshot, directory)
            finally:
                self.ctx.files.remove_tree(directory + ".lock")
        if not self.answers_ok(directory, sha[:12]):
            self.ctx.files.remove_tree(directory)
            raise Exit(2)
        return directory

    def produce(self, sha: str, cc: str, snapshot: str, directory: str) -> None:
        """The side resolved into a `.part` of this run's and renamed whole into `directory`, the lock held."""
        part = f"{directory}.part-{self.ctx.pid}-{random.randint(0, 32767)}"
        code, tree = self.resolver.tree_of(sha)
        if code != 0:
            self.ctx.harness_error(f"{cc}: laying out {sha[:12]} for its whole side failed (exit {code})")
            raise Exit(2)
        self.ctx.log(f"{cc}: resolving {sha[:12]} whole at {snapshot}")
        args = ["--at", snapshot, *self.answer_args, *(["--final"] if self.final else []), "--mirror-generation",
                self.key.mirror_gen]
        # a JVM of its own, never a kept one: the side is kept on disk and never asked of that JVM again, which would
        # only have held a JVM slot idle for its 10 minutes (2026-11-15: a what-if queued 390 s behind two such)
        if not self.resolver.resolve(tree, cc, part, args, serve=False) or not self.answers_ok(part, sha[:12]):
            self.ctx.files.remove_tree(part)
            raise Exit(2)
        self.ctx.files.remove_tree(directory)
        self.ctx.files.disk.rename(part, directory)  # raises when it cannot: said as an unchecked failure

    def lock(self, directory: str) -> None:
        """`<directory>.lock` held by this run; exit 2 when another kept it past the wait."""
        lock, started, said = directory + ".lock", self.ctx.seconds(), False
        self.ctx.files.make_directories(os.path.dirname(directory))
        while not self.ctx.files.claim_directory(lock):
            holder = self.read(os.path.join(lock, "pid"))
            step, said = lock_step(dead(holder), self.ctx.seconds() - started, self.lock_wait, said)
            self.at_poll(step, lock, holder)
        self.ctx.files.write_text(os.path.join(lock, "pid"), f"{self.ctx.pid}\n")

    def at_poll(self, step: LockStep, lock: str, holder: str) -> None:
        """One poll of a lock another run holds: break it, give up (exit 2), or wait."""
        if step is LockStep.BREAK:
            self.break_lock(lock, holder)
        elif step is LockStep.GIVE_UP:
            self.give_up(lock, holder)
        else:
            self.wait(step, holder)

    def break_lock(self, lock: str, holder: str) -> None:
        self.ctx.log(f"breaking the lock of {os.path.basename(lock[:-len('.lock')])} left by {holder} (no longer running)")
        self.ctx.files.remove_tree(lock)

    def give_up(self, lock: str, holder: str) -> None:
        self.ctx.harness_error(f"{self.ctx.cc}: another what-if (pid {holder or '?'}) has been resolving this "
                               f"side for {self.lock_wait}s ({lock})")
        raise Exit(2)

    def wait(self, step: LockStep, holder: str) -> None:
        """Sleep a poll, saying first (once per lock) whom it waits for."""
        if step is LockStep.SAY_AND_WAIT:
            self.ctx.log(f"{self.ctx.cc}: another what-if (pid {holder or '?'}) is resolving this side: waiting to "
                         "read it")
        self.ctx.sleep(self.lock_poll)

    def read(self, path: str) -> str:
        """`$(cat path 2>/dev/null)`: the file's text without its trailing newlines, "" when there is none."""
        return self.ctx.files.read_text_or(path, "").rstrip("\n")

    def names(self, directory: str) -> List[str]:
        """The names in `directory`, none when it is not one."""
        try:
            return self.ctx.files.list(directory)
        except OSError:
            return []

    def answers_ok(self, directory: str, label: str) -> bool:
        """Whether the side's live asks failed within the bound (answers.txt: WhatIfAnswers' `N live request(s) (...;
        F failed) ...`); past it, said."""
        line = self.read(os.path.join(directory, "answers.txt"))
        failed, asked = matched(r".*; ([0-9]+) failed\).*", line), matched(r"^([0-9]+) live request.*", line)
        if failed <= self.max_failed:
            return True
        self.ctx.harness_error(
            f"{self.ctx.cc}: answers failed: {failed} of {asked} live ask(s) of the {label} side failed (more than "
            f"{self.max_failed}, KINOWO_WHAT_IF_MAX_FAILED_ASKS): their questions are gaps the side took as pending, "
            "not moves -- the mirror not ready, or a service refusing; the side is not kept"
            + failed_asks(self.read(os.path.join(directory, "run.log"))))
        return False


def failed_asks(run_log: str) -> str:
    """The distinct `host url` of the final failures WhatIfAnswers.Throttled logged (`[what-if] failed host url ...`), as
    a line each after the harness error's text; "" when the log names none."""
    seen = sorted({" ".join(line.split()[2:4]) for line in run_log.splitlines() if line.startswith("[what-if] failed ")})
    return "".join(f"\n  failed: {ask}" for ask in seen)


def dead(holder: str) -> bool:
    """Whether the lock names a holder that is no longer running."""
    return bool(holder) and not alive(holder)
