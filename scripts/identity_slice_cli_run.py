"""DECIDING A SLICE AT A REF (scripts/identity_slice_cli.py): a tree's scripts.IdentitySlice run over the recording --
through the ref's KEPT JVM with --serve (one per tree, ref, country, recording and filed answers, started when none is,
its JVM slot held by its keeper beside it: `--keep-served`), else in a JVM of its own under a JVM slot. Every JVM
sequence that takes a slot is scripts/identity-tools's (identity_java_slotted_to, identity_kept_jvm_start,
identity_kept_jvm_request): a slot is a lock its process holds, never this one's."""
from __future__ import annotations

import os
from typing import Callable, List, Sequence

from identity_tooling.ci.identity_kept_jvms import KeptJvmFiles, Listen, alive, is_socket, listen_state, read, remove  # (scripts/lib)
from identity_slice_cli_context import LABEL, Context
from identity_slice_cli_keys import Keys

SLICE = "scripts.IdentitySlice"
KEPT_PATTERN = r"scripts\.IdentitySlice"
GONE = (111, 112)  # kept_jvm_call: nothing listens at the socket / the JVM went away mid-request
WENT_AWAY = -1     # attempt(): the kept JVM went away mid-request (GONE, said)


def went_away(status: int) -> bool:
    """The request's status says the kept JVM was not there to answer."""
    return status in GONE


def needs_start(socket_up: bool, jvm_alive: Callable[[], bool]) -> bool:
    """No kept JVM is listening: its socket is gone, or the process its pid file names is (asked only when the socket is up)."""
    return not (socket_up and jvm_alive())


def serves_kept(serve: str, mirror: str, faith: str) -> bool:
    """The slice goes to the ref's kept JVM: asked for (`--serve` on), and no mirror or faith run, which a kept JVM
    does not open (`mirror` and `faith` are empty when off)."""
    return serve == "1" and not mirror and not faith


def index_args(code: str, results: str, threads: str) -> List[str]:
    """The index key, the filed answers and the thread count, as IdentitySlice's arguments."""
    return ["--index-key", code, *(["--results", results] if results else []), *(["--threads", threads] if threads else [])]


def start_failure(state: Listen, limit: int) -> str:
    """What to say of a start that ended in `state`: nothing once it is listening."""
    if state is Listen.DIED:
        return "the kept JVM did not start"
    if state is Listen.TIMED_OUT:
        return f"the kept JVM did not listen within {limit}s: stopped ($KINOWO_IDENTITY_SLICE_START_SECONDS)"
    return ""


class Slicer:
    def __init__(self, ctx: Context, keys: Keys, keeper: str) -> None:
        self.ctx, self.keys, self.keeper = ctx, keys, keeper
        self.kept = KeptJvmFiles(ctx.files, ctx.runner, ctx.env, ctx.log, os.path.join(ctx.cache, "serve"), KEPT_PATTERN)
        # A kept JVM's idle exit: as sbt-warm's kept server's, 10 minutes, not 30 -- each holds a JVM slot while idle
        self.idle_minutes = ctx.knob("KINOWO_IDENTITY_SLICE_IDLE_MINUTES", "10")

    def run_at(self, tree: str, ref: str, out: str, args: Sequence[str], stdout: str = "-") -> int:
        """That tree's IdentitySlice of the slice `args` select, its takes into `out` and what it prints into `stdout`."""
        o = self.ctx.o
        code = self.keys.code_key(self.keys.ref_of(ref))
        more = index_args(code, self.keys.results_of(code, o.run), o.threads)
        if serves_kept(o.serve, o.mirror, o.faith):
            return self.serve_at(tree, ref, out, [*more, *args], stdout)
        cp = self.ctx.classpath(tree)
        if cp is None:
            return 1
        return self.ctx.java(tree, stdout, "-", ["-cp", cp, SLICE, *self.opened(ref), "--labels", o.labels, "--families",
                                                 o.families, "--out", out, *self.ctx.mirror_args, *more, *args])

    def opened(self, ref: str) -> List[str]:
        """What a JVM opens the recording with: the country, the recording, its cache and the ref."""
        o = self.ctx.o
        return [o.cc, "--recording", self.ctx.recording, "--cache", f"{self.ctx.cache}/slice/{o.run}", "--ref", ref]

    def serve_at(self, tree: str, ref: str, out: str, args: Sequence[str], stdout: str) -> int:
        """The batch sent to the ref's kept JVM, started when none is: the recording opened and the index loaded once
        per (tree, ref, country, recording, filed answers), not once per call. A JVM that died is started again."""
        key = Keys.serve_key(tree, ref, self.ctx.o.cc, self.ctx.recording, self.ctx.o.families)
        sock = self.kept.path(key, ".sock")
        rc = self.attempt(tree, ref, key, sock, out, args, stdout)
        if rc == WENT_AWAY:
            rc = self.attempt(tree, ref, key, sock, out, args, stdout)
        return 1 if rc == WENT_AWAY else rc

    def attempt(self, tree: str, ref: str, key: str, sock: str, out: str, args: Sequence[str], stdout: str) -> int:
        """One request of the kept JVM, started when none is: its status, 1 when none could start, WENT_AWAY when the
        JVM died mid-request (said, its socket removed, for the next attempt to start another)."""
        if not self.ensured(tree, ref, key, sock):
            return 1
        # this request's cores (the JVM gate): the keeper holds only the memory
        argv = self.ctx.command("identity_kept_jvm_request", [LABEL, "slice", "-", sock, "--labels", self.ctx.o.labels,
                                                              "--out", out, *args]).argv
        rc = self.ctx.run(argv, stdout)
        if went_away(rc):
            return self.gone(rc, sock)
        return rc

    def ensured(self, tree: str, ref: str, key: str, sock: str) -> bool:
        """A kept JVM listens at `sock`, started when none did; False (said) when it could not."""
        if needs_start(is_socket(self.ctx.files, sock), lambda: alive(read(self.ctx.files, self.kept.path(key, ".pid")) or "0")):
            return self.start(tree, ref, key, sock)
        return True

    def gone(self, rc: int, sock: str) -> int:
        self.ctx.log(f"the kept JVM went away ({rc}): starting another")
        remove(self.ctx.files, sock)
        return WENT_AWAY

    def start(self, tree: str, ref: str, key: str, sock: str) -> bool:
        """A kept JVM of the tree started and listening at `sock`; False (said) when it did not."""
        cp = self.ctx.classpath(tree)
        if cp is None:
            return False
        self.ctx.files.make_directories(self.kept.dir)
        remove(self.ctx.files, sock)
        # an edit of this checkout is a new ref key, and each kept JVM holds up to 6 GB: the older state's is stopped
        self.kept.drop_older(key, tree, f"stopped the kept JVM of an older state of {tree}")
        log = self.kept.path(key, ".log")
        self.ctx.log(f"starting a kept JVM for {ref[:24]} (log {log}; stops after {self.idle_minutes} idle minutes)")
        # ONE JVM, ONE SLOT: this call takes a slot (the memory gate first) and hands it to a keeper beside the JVM,
        # which holds it until the JVM has gone; a call reaching a live kept JVM takes none
        java = ["-cp", cp, SLICE, *self.opened(ref), "--index-key", self.keys.code_key(self.keys.ref_of(ref)),
                "--families", self.ctx.o.families, "--serve", sock, "--idle-minutes", self.idle_minutes]
        return self.listening(self.kept.start(self.ctx.shell, LABEL, tree, key, self.keeper, java), sock, log)

    def listening(self, pid: str, sock: str, log: str) -> bool:
        """Waits for the JVM to listen: one alive but never listening (stuck loading, a deadlock) is stopped at the
        deadline, not waited on forever."""
        limit = int(self.ctx.knob("KINOWO_IDENTITY_SLICE_START_SECONDS", "900"))
        state = self.waited(pid, sock, limit)
        said = start_failure(state, limit)
        if not said:
            return True
        return self.gave_up(state, pid, log, said)

    def waited(self, pid: str, sock: str, limit: int) -> Listen:
        """The state the wait ended in: LISTENING, DIED or TIMED_OUT."""
        started = self.ctx.clock()
        state = self.state(pid, sock, started, limit)
        while state is Listen.WAITING:
            self.ctx.sleep(1)
            state = self.state(pid, sock, started, limit)
        return state

    def state(self, pid: str, sock: str, started: float, limit: int) -> Listen:
        return listen_state(is_socket(self.ctx.files, sock), alive(pid), int(self.ctx.clock()) - int(started), limit)

    def gave_up(self, state: Listen, pid: str, log: str, said: str) -> bool:
        if state is Listen.TIMED_OUT:
            self.kept.stop(pid)
            remove(self.ctx.files, self.kept.path(os.path.basename(log)[:-len(".log")], ".pid"))
        self.ctx.tail(20, log)
        self.ctx.log(said)
        return False

    def stop_all(self) -> None:
        self.kept.stop_all((".sock", ".tree", ".keeper.log"))
