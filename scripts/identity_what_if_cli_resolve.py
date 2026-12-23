"""RESOLVING A SIDE (scripts/identity_what_if_cli.py): a ref's tree laid out once (scripts/identity-tools's identity_tree,
this checkout's tool files dropped in) and compiled once (identity_classpath), and services.identity.WhatIfResolve run
over it -- through the tree's KEPT JVM (one per tree and code, started when none is, its JVM slot held by its keeper:
`--keep-served`), or a JVM of its own under a slot (--no-serve, and every whole side). Every JVM sequence that takes a
slot is scripts/identity-tools's (identity_java_slotted, identity_kept_jvm_start, identity_kept_jvm_request): a slot is a
lock its process holds, never this one's."""
from __future__ import annotations

import hashlib
import os
from typing import Callable, List, Optional, Sequence, Tuple

from identity_what_if_cli_context import TOOL, TOOL_FILES, Context
from identity_tooling.ci.identity_kept_jvms import KeptJvmFiles, Listen, alive, is_socket, listen_state, read, remove, tail_to_stderr  # (scripts/lib)

WHAT_IF_RESOLVE = "services.identity.WhatIfResolve"
KEPT_PATTERN = r"services\.identity\.WhatIfResolve"
START_LIMIT = 300  # seconds a kept JVM has to listen
NO_KEPT_JVM = 3    # served's answer when no kept JVM could start (or went away twice): the caller runs a JVM of its own


def answered(code: int) -> bool:
    """The kept JVM gave an answer (success or failure), so no JVM of the caller's own is run."""
    return code != NO_KEPT_JVM


def needs_start(socket_up: bool, jvm_kept: Callable[[], bool]) -> bool:
    """No kept JVM is listening: its socket is gone, or its pid is no kept JVM's (asked only when the socket is up)."""
    return not (socket_up and jvm_kept())


def untracked_names(listing: str) -> List[str]:
    """The paths `git ls-files --others` listed, one a line: none for an empty listing (a checkout with no untracked
    source, whose one empty "name" was opened as the checkout itself)."""
    return [name for name in listing.split("\n") if name]


def start_failure(state: Listen) -> str:
    """What to say of a start that ended in `state`: nothing once it is listening."""
    if state is Listen.DIED:
        return "the kept JVM did not start"
    if state is Listen.TIMED_OUT:
        return f"the kept JVM did not listen in {START_LIMIT} s"
    return ""


class KeptJvms(KeptJvmFiles):
    """The kept JVMs under <cache>/what-if-serve: `<key>.pid`, `.sock`, `.tree`, `.log`, `.keeper.log` a tree and code."""

    def __init__(self, ctx: Context) -> None:
        super().__init__(ctx.files, ctx.runner, ctx.env, ctx.log, os.path.join(ctx.cache, "what-if-serve"), KEPT_PATTERN)
        self.ctx = ctx
        self.idle_minutes = ctx.knob("KINOWO_IDENTITY_WHAT_IF_IDLE_MINUTES", "10")


class Resolver:
    def __init__(self, ctx: Context, kept: KeptJvms, keeper: str) -> None:
        self.ctx, self.kept, self.keeper = ctx, kept, keeper

    def tree_of(self, ref: str) -> Tuple[int, str]:
        """(status, tree): this checkout for `.`, else the ref's laid-out tree."""
        if ref == ".":
            return 0, self.ctx.repo
        done = self.ctx.shell("identity_tree", [ref, *TOOL_FILES])
        return done.code, done.stdout.rstrip("\n")

    def classpath(self, tree: str) -> Optional[str]:
        done = self.ctx.shell("identity_classpath", [tree])
        return done.stdout.rstrip("\n") if done.code == 0 else None

    def classpath_fresh(self, tree: str) -> bool:
        return self.ctx.shell("identity_classpath_fresh", [tree]).code == 0

    def code_stamp(self, tree: str) -> str:
        """The code a tree runs: a ref's tree is its code; this checkout's, its commit and its uncommitted edits."""
        if tree != self.ctx.repo:
            return os.path.basename(tree)
        text = self.ctx.git("rev-parse", "HEAD").stdout + self.ctx.git("diff", "HEAD").stdout
        others = self.ctx.git("ls-files", "--others", "--exclude-standard", "--", "*.scala", "*.tsv").stdout
        for name in untracked_names(others):
            path = os.path.join(self.ctx.repo, name)
            text += f"{hashlib.sha1(self.ctx.files.read_bytes(path)).hexdigest()}  {path}\n"
        return hashlib.sha1(text.encode()).hexdigest()[:16]

    def resolve(self, tree: str, cc: str, out: str, args: Sequence[str], serve: bool) -> bool:
        """That tree's WhatIfResolve of `cc` into `out`: through its kept JVM, else (or with `serve` off) a JVM of its
        own. False: failed, said."""
        self.ctx.files.make_directories(out)
        code = self.kept_answer(tree, cc, out, args, serve)
        if answered(code):
            return code == 0
        return self.alone(tree, cc, out, args)

    def kept_answer(self, tree: str, cc: str, out: str, args: Sequence[str], serve: bool) -> int:
        """`served`'s answer, NO_KEPT_JVM without asking when `serve` is off."""
        return self.served(tree, cc, out, args) if serve else NO_KEPT_JVM

    def alone(self, tree: str, cc: str, out: str, args: Sequence[str]) -> bool:
        """A JVM of its own under a slot."""
        cp = self.classpath(tree)
        if cp is None:
            return False
        return self.ran_alone(tree, cc, out, cp, args)

    def ran_alone(self, tree: str, cc: str, out: str, cp: str, args: Sequence[str]) -> bool:
        log = os.path.join(out, "run.log")
        if self.ctx.shell("identity_java_slotted", [TOOL, tree, log, "-cp", cp, WHAT_IF_RESOLVE, cc, "--out", out,
                                                    *args]).code != 0:
            return self.failed(cc, tree, log)
        return True

    def failed(self, cc: str, tree: str, log: str) -> bool:
        tail_to_stderr(self.ctx.files, log, 30)
        self.ctx.log(f"{cc}: WhatIfResolve failed in {tree} (log {log})")
        return False

    def served(self, tree: str, cc: str, out: str, args: Sequence[str]) -> int:
        """The request through the tree's kept JVM: 0, 2 failed, 3 when no kept JVM could start."""
        key = hashlib.sha1(f"{tree}\n{self.code_stamp(tree)}\n".encode()).hexdigest()[:16]
        sock = self.kept.path(key, ".sock")
        self.ctx.files.make_directories(self.kept.dir)
        code = self.attempt(tree, cc, out, key, sock, args)
        if code is None:  # the JVM went away mid-request: one more try, with another
            code = self.attempt(tree, cc, out, key, sock, args)
        return NO_KEPT_JVM if code is None else code

    def attempt(self, tree: str, cc: str, out: str, key: str, sock: str, args: Sequence[str]) -> Optional[int]:
        """One go at the kept JVM, started when none is: 0, 2 failed, 3 when none could start, None when it went away."""
        started = self.ensured(tree, key, sock)
        if started:
            return started
        code = self.request(tree, cc, out, sock, args)
        return None if code == NO_KEPT_JVM else code

    def ensured(self, tree: str, key: str, sock: str) -> int:
        """0 when a kept JVM listens at `sock`, started when none did; else start_kept's failure."""
        if needs_start(is_socket(self.ctx.files, sock), lambda: self.kept.is_kept(read(self.ctx.files, self.kept.path(key, ".pid")))):
            return self.start_kept(tree, key, sock)
        return 0

    def request(self, tree: str, cc: str, out: str, sock: str, args: Sequence[str]) -> int:
        """One request of the kept JVM at `sock` (its cores its own: identity_kept_jvm_request): 0, 2 failed, 3 when
        the JVM went away (said; its socket removed, for another to start)."""
        log = os.path.join(out, "run.log")
        rc = self.ctx.shell("identity_kept_jvm_request", [TOOL, "what-if", log, sock, cc, "--out", out, *args]).code
        if rc == 0:
            return 0
        if rc not in (111, 112):
            self.failed(cc, tree, log)
            return 2
        self.ctx.log(f"the kept JVM went away ({rc}): starting another")
        remove(self.ctx.files, sock)
        return NO_KEPT_JVM

    def start_kept(self, tree: str, key: str, sock: str) -> int:
        """A kept JVM of the tree started and listening at `sock`: 0, 2 when the tree does not compile, 3 when it
        did not start or listen."""
        cp = self.classpath(tree)
        if cp is None:
            return 2
        remove(self.ctx.files, sock)
        self.kept.drop_older(key, tree)
        log = self.kept.path(key, ".log")
        self.ctx.log(f"starting a kept JVM for {tree} (log {log}; stops after {self.kept.idle_minutes} idle minutes)")
        java: List[str] = ["-cp", cp, WHAT_IF_RESOLVE, "--serve", sock, "--idle-minutes", self.kept.idle_minutes]
        return self.listening(self.kept.start(self.ctx.shell, TOOL, tree, key, self.keeper, java), sock, log)

    def listening(self, pid: str, sock: str, log: str) -> int:
        state = self.waited(pid, sock)
        said = start_failure(state)
        if not said:
            return 0
        return self.gave_up(state, pid, log, said)

    def waited(self, pid: str, sock: str) -> Listen:
        """The state the wait ended in: LISTENING, DIED or TIMED_OUT."""
        started = self.ctx.seconds()
        state = self.state(pid, sock, started)
        while state is Listen.WAITING:
            self.ctx.sleep(1)
            state = self.state(pid, sock, started)
        return state

    def state(self, pid: str, sock: str, started: float) -> Listen:
        return listen_state(is_socket(self.ctx.files, sock), alive(pid), self.ctx.seconds() - started, START_LIMIT)

    def gave_up(self, state: Listen, pid: str, log: str, said: str) -> int:
        if state is Listen.TIMED_OUT:
            self.kept.stop(pid)
        else:
            tail_to_stderr(self.ctx.files, log, 20)
        self.ctx.log(said)
        return 3
