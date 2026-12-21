#!/usr/bin/env python3
"""A MongoDB of the caller's OWN: a single-node replica set on a free port, its data in a temporary directory, removed
when the caller ends:

  own_mongod.py run <tag> -- <command...>  starts it detached, says `==> mongod <version> of this run's own on :<port>
                                           (<dir>)`, runs <command> with OWN_MONGOD_URI (mongodb://127.0.0.1:<port>/?
                                           directConnection=true), OWN_MONGOD_PORT, OWN_MONGOD_DATA and OWN_MONGOD_PID in
                                           its environment, then ends the server and removes its data -- however the command
                                           ends (a TERM, INT or HUP is passed on to it first). Exit: the command's; 1 when
                                           the server is not OURS and PRIMARY (said on stderr: no mongod or mongosh
                                           installed, the server gone or not ours, never PRIMARY), the server ended too.
  own_mongod.py start <tag> <state file>   starts it detached, writes `<pid> <data dir> <port>` into <state file> at once
                                           (so a start that fails after it still leaves its server and directory for
                                           `stop`), says the same line and exits 0 when the server is OURS and PRIMARY
  own_mongod.py stop <pid> <data dir>      ends it (TERM, KILL after 30 s) and removes its data; safe on a server gone

Why not the shared mongod on :28017: every agent on this Mac writes to it at once -- another itAll, an identity shadow
over a whole country, a convergence leg -- and a server's capacity is shared even when its databases are not. On
2026-10-12 an itAll on a unique MONGODB_DB prefix still failed seven suites, every one on a Mongo round trip past its
10 s budget: the server's 12 write tickets were all out with 29 writers queued, writes waited 4-5 s on the journal
(`waitForWriteConcernDurationMillis`) behind another agent's identity shadow, and flow control throttled whoever was
left. Each suite passed alone. And :28017 also holds the local prod mirror, which nothing but its tailer writes.

A replica set because change streams and the staging fold's transactions need one; a 1 GB cache so several agents'
servers fit in memory side by side. $IT_LOCAL_START_SECONDS (default 60) bounds each of the two waits: for the server
to answer, then to become PRIMARY. The set is initiated with mongo_local.throwaway_replica_set_initiate
(writeConcernMajorityJournalDefault: false -- a majority write acknowledged once applied, as CI's throwaway set; its
reason is there). The server runs apart from the caller's descriptors (a held JVM slot's among them), so one left
behind by a killed run holds none of its locks.
Tests: scripts/own_mongod_test.py."""
from __future__ import annotations

import os
import signal
import subprocess
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Mapping, MutableMapping, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import gate_run  # noqa: E402
from mongo import mongo_local, port_probe  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402

HOMEBREW = "/opt/homebrew/opt"
STOP_SECONDS = 30
LOG_LINES = 20


@dataclass(frozen=True)
class World:
    """What starting and ending a server touches, injected: the process table, the clock, commands and a free port."""
    alive: Callable[[int], bool]
    pause: Callable[[float], None]
    ask: Callable[[Sequence[str]], str]          # a command's stdout, empty when it fails
    spawn: Callable[[Sequence[str]], int]        # a command started detached, its pid
    send: Callable[[int, int], bool]
    free_port: Callable[[], str]


class Started:
    """The servers this process started: reaped once they end (`run` ends its server in the process that started it)."""

    def __init__(self) -> None:
        self.by_pid: Dict[int, "subprocess.Popen[bytes]"] = {}

    def spawn(self, argv: Sequence[str]) -> int:
        server = machine.spawn(argv, machine.Ran(out=machine.QUIET, err=machine.QUIET), own_group=True)
        self.by_pid[server.pid] = server
        return server.pid

    def alive(self, pid: int) -> bool:
        return self.by_pid[pid].poll() is None if pid in self.by_pid else machine.alive(pid)


def ask(argv: Sequence[str]) -> str:
    code, out = machine.output(argv)
    return out.strip() if code == 0 else ""


def real_world() -> World:
    started = Started()
    return World(started.alive, machine.sleep, ask, started.spawn, machine.send, port_probe.free_port)


@dataclass(frozen=True)
class Server:
    mongod: str
    mongosh: str
    pid: int
    data: str
    port: str

    @property
    def uri(self) -> str:
        return f"mongodb://127.0.0.1:{self.port}/?directConnection=true"

    @property
    def log(self) -> str:
        return os.path.join(self.data, "mongod.log")


def on_path(name: str, path: str, files: tool_files.Files) -> Optional[str]:
    """`command -v`: the first directory of `path` holding an executable of that name."""
    return next((c for c in (os.path.join(d, name) for d in path.split(os.pathsep) if d) if files.is_file(c)), None)


def find_mongod(env: Mapping[str, str], files: tool_files.Files) -> Optional[str]:
    """mongod on the PATH, else Homebrew's mongodb-community*."""
    homebrew = files.list(HOMEBREW) if files.is_dir(HOMEBREW) else []
    candidates = (os.path.join(HOMEBREW, d, "bin", "mongod") for d in homebrew if d.startswith("mongodb-community"))
    return on_path("mongod", env.get("PATH", ""), files) or next((c for c in candidates if files.is_file(c)), None)


def log_tail(files: tool_files.Files, server: Server) -> str:
    return "\n".join(files.read_text_or(server.log, "").splitlines()[-LOG_LINES:])


class Wait:
    """The two waits of a start, each bounded by `seconds`: for the server to answer as OURS, then to become PRIMARY."""

    def __init__(self, server: Server, seconds: int, files: tool_files.Files, world: World) -> None:
        self.server, self.seconds, self.files, self.world = server, seconds, files, world

    def shell(self, expression: str) -> str:
        """What mongosh evaluates `expression` to against the server ('' when it cannot be asked)."""
        return self.world.ask([self.server.mongosh, "--quiet", self.server.uri, "--eval", expression])

    def ours(self) -> bool:
        """The free port is only free when it was picked: another agent's server can take it before ours binds, and a
        bare ping would then pass against THAT server -- this run writing into another run's databases. It is ours only
        when it serves our data directory."""
        server = self.server
        for _ in range(self.seconds):
            if not self.world.alive(server.pid):
                print(f"mongod exited on start — see {server.log}:", file=sys.stderr)
                print(log_tail(self.files, server), file=sys.stderr)
                return False
            if self.shell("db.serverCmdLineOpts().parsed.storage.dbPath") == server.data:
                return True
            self.world.pause(1)
        print(f"no mongod of this run's own answered on :{server.port} within {self.seconds}s (another server holds the "
              "port?)", file=sys.stderr)
        return False

    def primary(self) -> bool:
        """Change streams and the staging fold's transactions need a primary: without one every suite fails, far from here."""
        server = self.server
        self.shell(mongo_local.throwaway_replica_set_initiate(f"127.0.0.1:{server.port}"))
        for _ in range(self.seconds):
            if self.shell("rs.status().myState") == "1":
                return True
            self.world.pause(1)
        print(f"mongod on :{server.port} did not become PRIMARY within {self.seconds}s — see {server.log}", file=sys.stderr)
        print(log_tail(self.files, server), file=sys.stderr)
        return False


def spawn(mongod: str, mongosh: str, tag: str, files: tool_files.Files, world: World) -> Server:
    data = files.disk.make_scratch(f"kinowo-{tag}-mongo.")
    port = world.free_port()
    argv = [mongod, "--replSet", "rs0", "--bind_ip", "127.0.0.1", "--port", port, "--dbpath", data,
            "--wiredTigerCacheSizeGB", "1", "--logpath", os.path.join(data, "mongod.log")]
    return Server(mongod, mongosh, world.spawn(argv), data, port)


def missing(env: Mapping[str, str], files: tool_files.Files) -> Optional[str]:
    """What a start lacks (said), None when mongod and mongosh are both there."""
    if not find_mongod(env, files):
        return "no mongod on PATH or under /opt/homebrew/opt/mongodb-community* (brew install mongodb-community@7.0)"
    return None if on_path("mongosh", env.get("PATH", ""), files) else "no mongosh on PATH (brew install mongosh)"


def launch(tag: str, env: Mapping[str, str], files: tool_files.Files, world: World,
           noted: Callable[[Server], None]) -> Optional[Server]:
    """A server of this run's own, OURS and PRIMARY, said; None (said why) otherwise. `noted` is told of the server as
    soon as it is spawned, so a start that fails after it still leaves its server and directory for the caller's stop."""
    lacking = missing(env, files)
    if lacking:
        print(lacking, file=sys.stderr)
        return None
    mongod, mongosh = find_mongod(env, files) or "", on_path("mongosh", env.get("PATH", ""), files) or ""
    server = spawn(mongod, mongosh, tag, files, world)
    noted(server)
    waits = Wait(server, int(env.get("IT_LOCAL_START_SECONDS") or 60), files, world)
    if not (waits.ours() and waits.primary()):
        return None
    version = (world.ask([mongod, "--version"]).splitlines() or [""])[0].split()[-1:]
    print(f"==> mongod {''.join(version)} of this run's own on :{server.port} ({server.data})")
    return server


def start(tag: str, state: str, env: Mapping[str, str], files: tool_files.Files, world: World) -> int:
    noted = lambda server: files.write_text(state, f"{server.pid} {server.data} {server.port}\n")  # noqa: E731
    return 0 if launch(tag, env, files, world, noted) else 1


def served(server: Server, command: Sequence[str], env: Mapping[str, str]) -> int:
    """The command run with the server's variables."""
    child = {**env, "OWN_MONGOD_URI": server.uri, "OWN_MONGOD_PORT": server.port, "OWN_MONGOD_DATA": server.data,
             "OWN_MONGOD_PID": str(server.pid)}
    return gate_run.run_child("own-mongod", command, env=child)


def run(tag: str, command: Sequence[str], env: MutableMapping[str, str], files: tool_files.Files, world: World) -> int:
    """The command with the server's variables, the server ended after it: a failed start ends it too."""
    spawned: List[Server] = []
    try:
        server = launch(tag, env, files, world, spawned.append)
        if server is None:
            return 1
        return served(server, command, env)
    finally:
        stop_all(spawned, files, world)


def stop_all(spawned: Sequence[Server], files: tool_files.Files, world: World) -> None:
    """Every server this run started, ended with its data directory."""
    for server in spawned:
        stop(server.pid, server.data, files, world)


def stop(pid: int, data: str, files: tool_files.Files, world: World) -> int:
    if pid > 0 and world.alive(pid):
        world.send(pid, signal.SIGTERM)
        for _ in range(STOP_SECONDS):
            if not world.alive(pid):
                break
            world.pause(1)
        world.send(pid, signal.SIGKILL)
    if data:
        files.disk.remove_tree(data)
    return 0


def main(argv: Sequence[str], env: MutableMapping[str, str], files: tool_files.Files, world: World) -> int:
    if len(argv) >= 4 and argv[0] == "run" and argv[2] == "--":
        return run(argv[1], argv[3:], env, files, world)
    if len(argv) == 3 and argv[0] == "start":
        return start(argv[1], argv[2], env, files, world)
    if len(argv) == 3 and argv[0] == "stop":
        return stop(int(argv[1]) if argv[1].isdigit() else 0, argv[2], files, world)
    print("usage: own_mongod.py run <tag> -- <command...> | start <tag> <state file> | stop <pid> <data dir>", file=sys.stderr)
    return 64


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_files.Files.here(), real_world()))
