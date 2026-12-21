#!/usr/bin/env python3
"""Keep a local mirror of prod's /debug data in sync, continuously, so the dev `/debug` pages read from a fast LAN Mongo
instead of over the prod ssh tunnel -- where the corpus scan takes 30-60 s and every per-row read pays a ~110 ms
round-trip. Per mirrored database: ensure the local mirror Mongo is up (start-local-mongo.sh), ensure prod is reachable
through the tunnel, seed the mirrored collections when the mirror is empty, has drifted too far to catch up by resuming
or is missing one (or `--reseed` to force), tail prod's change stream into it, restarting on disconnect, and notice
mirror-targets.js changing under it (the tailers restart on the new list) and the daemon's own code changing (it exits,
for launchd or service.sh to restart it on the new code).

WHICH databases and collections are mirrored lives in mirror-targets.js. Each database gets its OWN supervisor process
(mirror_supervisor.py): a change stream is per database here, and mongosh is single-threaded. ONE tunnel keeper process
(mirror_keeper.py) owns the prod forward; the parent (this file) starts them, publishes the collection-list digest,
trims its log, sweeps up what an earlier run left behind (mirror_upkeep.py), and exits the moment a supervisor is gone,
so launchd restarts a clean process rather than a live pid with nothing tailing. Every child polls whether the parent
is gone and exits by itself (a parent SIGKILLed takes no tailer or ssh with it). Every line, ours and every child's, is
dated on its way out (log-path.sh's stamp_lines).

Reads, from the environment:
  MONGODB_URI                prod = source. A SECRET: when it is not set, the daemon re-runs itself under
                             `secrets run movies MONGODB_URI` (one Touch ID); the tunnel form is derived from it.
  MONGODB_MOVIES_MIRROR_URI  local = target (default mongodb://127.0.0.1:$LOCAL_MIRROR_PORT/kinowo_prod_mirror?...)
  KINOWO_MIRROR_DBS          optional, space/comma-separated prod databases (default: every kinowo* the tunnel lists)
  KINOWO_MIRROR_*            the knobs mirror_settings.py lists
Long-running: leave it in its own terminal (Ctrl-C stops it), or run it as a login agent (service.sh). The web app
reads the mirror only when ITS MONGODB_MOVIES_MIRROR_URI is set.

  scripts/local-mirror/mirror.sh [--reseed]
  (internal: mirror.py --supervise <db> <0|1>, mirror.py --keep-tunnel -- the daemon's own children)"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import threading
from typing import Callable, Dict, List, Sequence

import mirror_keeper
import mirror_supervisor
import mirror_upkeep
from mirror_settings import Pauses, Settings, Stopped, here, say, warn
from mongo import port_probe
from processes import machine
from seams.tool_files import Files

THREAD_JOIN = 10  # seconds a stop waits for each upkeep thread to reach its next pause


def under_the_vault(argv: List[str]) -> int:
    """MONGODB_URI unset: start over under `secrets run` (exec), or 1 when there is no vault CLI to ask."""
    if not machine.on_path("secrets", None):
        print("[vault] MONGODB_URI not set, and no `secrets` CLI on PATH to read it from the vault", file=sys.stderr)
        return 1
    machine.replace(["secrets", "run", "movies", "MONGODB_URI", "--", sys.executable, os.path.abspath(__file__), *argv])


def stamp_output(env: Dict[str, str]) -> None:
    """Our stdout and stderr, and every child's, through log-path.sh's stamp_lines (a process of its own, so it
    outlives a parent killed outright and dates the children's last lines too)."""
    read, write = os.pipe()
    machine.spawn(["bash", "-c", '. "$1"; stamp_lines', "stamp", here("log-path.sh")], machine.Ran(env=env), stdin=read)
    os.close(read)
    sys.stdout.flush()
    sys.stderr.flush()
    os.dup2(write, 1)
    os.dup2(write, 2)
    os.close(write)


def last_line_words(output: str) -> List[str]:
    """The words of the output's last line (mongosh's answer, after anything it printed first); none for no output."""
    lines = output.splitlines()
    return lines[-1].split() if lines else []


def reseed_flag(force: bool) -> str:
    """The supervise role's third argument: "1" to re-seed from scratch, "0" to resume."""
    return "1" if force else "0"


class Parent:
    def __init__(self, settings: Settings, force: bool, files: Files) -> None:
        self.files = files
        self.settings = settings
        self.force = force
        self.pause = Pauses()
        self.tunnel = settings.tunnel(self.pause)
        self.children: List["subprocess.Popen[bytes]"] = []
        self.threads: List[threading.Thread] = []

    def spawn(self, *role: str) -> "subprocess.Popen[bytes]":
        child = machine.spawn([sys.executable, os.path.abspath(__file__), *role], machine.Ran(env=self.settings.child_env()))
        self.children.append(child)
        return child

    def stop(self) -> None:
        """TERM every child (the keeper closes the forward it holds on it), drop the digest file."""
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        signal.signal(signal.SIGINT, signal.SIG_IGN)
        for child in self.children:
            if child.poll() is None:
                child.terminate()
        self.pause.stop()
        self.join_background()
        if self.settings.targets_file:
            self.files.remove(self.settings.targets_file)

    def run(self) -> int:
        self.spawn("--keep-tunnel")
        waits = 0
        while not (self.settings.local_mongo() and self.tunnel.answers()):
            if waits % 12 == 0:
                say(f"waiting for local Mongo + tunnel (~{waits * 5}s so far)…")
            waits += 1
            self.pause("5")
        databases = self.databases()
        if not databases:
            warn("no kinowo* databases found via the tunnel — is MONGODB_URI right?")
            return 1
        say(f"mirroring: {' '.join(databases)}")
        return self.mirror(databases)

    def databases(self) -> List[str]:
        return self.configured_databases() or self.listed_databases()

    def configured_databases(self) -> List[str]:
        """The databases KINOWO_MIRROR_DBS names (space or comma separated), none when it is unset."""
        return self.settings.env.get("KINOWO_MIRROR_DBS", "").replace(",", " ").split()

    def listed_databases(self) -> List[str]:
        """The tunnel's kinowo* databases, as mongosh lists them."""
        listing = self.settings.mongosh(
            "--quiet", "--eval", "db.adminCommand({listDatabases:1,nameOnly:true}).databases.map(d=>d.name)"
            '.filter(n=>/^kinowo/.test(n)).join(" ")')
        # a mongosh that cannot start raises: no databases listed is not "mongosh missing"
        return last_line_words(machine.run(listing, machine.Ran(out=machine.PIPE, err=machine.QUIET, raises=True))[1])

    def mirror(self, databases: List[str]) -> int:
        path = self.files.temporary_file("kinowo-mirror-targets.", "", parent=self.temporary_parent())
        self.settings = Settings(self.settings.env, self.settings.source, self.settings.target, self.settings.parent,
                                 path, self.settings.probe, self.settings.locks)
        self.publish(mirror_upkeep.targets_fingerprint(self.settings))
        code = mirror_upkeep.code_fingerprint()
        poll = self.settings.knob("TARGETS_POLL", "60")
        say(f"watching mirror-targets.js for collection changes, and the sync scripts for edits (every {poll}s)")
        supervisors = self.spawn_supervisors(databases)
        say(f"{len(supervisors)} tailer(s) running (Ctrl-C to stop)…")
        log = mirror_upkeep.log_path(self.settings.env)
        mirror_upkeep.rotate_log(log)
        mirror_upkeep.sweep_orphans(self.settings.env)
        self.background(self.upkeep, log)
        self.background(self.watch_code, code, poll)
        return self.await_supervisor_exit(supervisors)

    def temporary_parent(self) -> str:
        """The directory the targets file is made in: $TMPDIR, else /tmp."""
        return self.settings.env.get("TMPDIR") or "/tmp"

    def spawn_supervisors(self, databases: List[str]) -> List["subprocess.Popen[bytes]"]:
        """One supervisor per database, each re-seeding from scratch when --reseed was given."""
        flag = reseed_flag(self.force)
        return [self.spawn("--supervise", db, flag) for db in databases]

    def background(self, work: Callable[..., None], *args: str) -> None:
        """`work` in a thread that stop() joins: no thread may be writing when the process exits. One still writing at
        the interpreter's shutdown keeps stdout's or stderr's lock, and the exit's flush then aborts the daemon (Fatal
        Python error: _enter_buffered_busy, exit -6 at a TERM on CI, 2026-11-28)."""
        thread = threading.Thread(target=self.quietly, args=(work, args), daemon=True)
        self.threads.append(thread)
        thread.start()

    def join_background(self) -> None:
        for thread in self.threads:
            thread.join(THREAD_JOIN)

    @staticmethod
    def quietly(work: Callable[..., None], args: Sequence[str]) -> None:
        """A stop ends `work` at its next pause without a word: threading prints the traceback of every exception that
        ends a thread but SystemExit itself, and Stopped is only a subclass of it."""
        try:
            work(*args)
        except Stopped:
            pass

    def publish(self, digest: str) -> None:
        if digest:
            self.files.write_text(self.settings.targets_file, digest + "\n")

    def upkeep(self, log: str) -> None:
        while True:
            self.pause("300")
            mirror_upkeep.rotate_log(log)
            mirror_upkeep.sweep_orphans(self.settings.env)

    def watch_code(self, code: str, poll: str) -> None:
        """Re-reads the collection list for the tailers; new CODE needs the supervisors themselves replaced."""
        while True:
            self.pause(poll)
            self.publish(mirror_upkeep.targets_fingerprint(self.settings))
            now = mirror_upkeep.code_fingerprint()
            if code and now and now != code:
                say("sync scripts changed on disk — exiting so the supervisor restarts on them")
                machine.send(machine.own_pid(), signal.SIGTERM)
                return

    def await_supervisor_exit(self, supervisors: List["subprocess.Popen[bytes]"]) -> int:
        while True:
            for child in supervisors:
                if child.poll() is not None:
                    say(f"database supervisor {child.pid} is gone — exiting so launchd restarts the sync")
                    return 143
            self.pause(self.settings.knob("LIVENESS_POLL", "5"))


def daemon(argv: List[str], env: Dict[str, str]) -> int:
    if not env.get("MONGODB_URI"):
        return under_the_vault(argv)
    stamp_output(env)
    parent = Parent(Settings.for_parent(env, env["MONGODB_URI"], port_probe.SocketProbe()), argv[:1] == ["--reseed"],
                    Files.here())
    signal.signal(signal.SIGTERM, parent.pause.on_signal)  # it stops at its next pause, mirror_settings.Stopped
    signal.signal(signal.SIGINT, parent.pause.on_signal)
    try:
        return parent.run()
    finally:
        parent.stop()


def main(argv: List[str]) -> int:
    env = dict(machine.environment())
    if argv[:1] == ["--supervise"] and len(argv) == 3:
        return mirror_supervisor.supervise(env, argv[1], argv[2] == "1", Files.here())
    if argv == ["--keep-tunnel"]:
        return mirror_keeper.keep_tunnel(env)
    return daemon(argv, env)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
