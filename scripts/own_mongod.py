#!/usr/bin/env python3
"""A MongoDB of the caller's OWN: a single-node replica set on a free port, its data in a temporary directory, removed
when the caller ends. scripts/own-mongod.sh is the shell library a caller SOURCES (scripts/it-local.sh: `own_mongod_start
<tag>` sets OWN_MONGOD_URI, OWN_MONGOD_PORT, OWN_MONGOD_DATA and OWN_MONGOD_PID; `own_mongod_stop` ends it); this is what
those two functions run:

  own_mongod.py start <tag> <state file>   starts it detached, writes `<pid> <data dir> <port>` into <state file> at once
                                           (so a start that fails after it still leaves its server and directory for
                                           `stop`), says `==> mongod <version> of this run's own on :<port> (<dir>)` and
                                           exits 0 when the server is OURS and PRIMARY; else says why (stderr) and exits 1:
                                           no mongod or mongosh installed, the server gone or not ours, never PRIMARY.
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

import glob
import os
import shutil
import signal
import sys
from dataclasses import dataclass
from typing import Mapping, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from mongo import mongo_local, port_probe  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402

FALLBACK_MONGOD = "/opt/homebrew/opt/mongodb-community*/bin/mongod"
STOP_SECONDS = 30
LOG_LINES = 20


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


def find_mongod(env: Mapping[str, str]) -> Optional[str]:
    found = shutil.which("mongod", path=env.get("PATH"))
    if found:
        return found
    return next((c for c in sorted(glob.glob(FALLBACK_MONGOD)) if os.access(c, os.X_OK)), None)


def log_tail(files: tool_files.Files, data: str) -> str:
    return "\n".join(files.read_text_or(os.path.join(data, "mongod.log"), "").splitlines()[-LOG_LINES:])


def shell(server: Server, expression: str) -> str:
    """What mongosh evaluates `expression` to against the server ('' when it cannot be asked)."""
    return machine.output([server.mongosh, "--quiet", server.uri, "--eval", expression])[1].strip()


def spawn(mongod: str, mongosh: str, tag: str) -> Server:
    data = tool_files.LocalDisk().make_scratch(f"kinowo-{tag}-mongo.")
    port = port_probe.free_port()
    argv = [mongod, "--replSet", "rs0", "--bind_ip", "127.0.0.1", "--port", port, "--dbpath", data,
            "--wiredTigerCacheSizeGB", "1", "--logpath", os.path.join(data, "mongod.log")]
    proc = machine.spawn(argv, machine.Ran(out=machine.QUIET, err=machine.QUIET), own_group=True)
    return Server(mongod, mongosh, proc.pid, data, port)


def await_ours(server: Server, seconds: int, files: tool_files.Files) -> bool:
    """The free port is only free when it was picked: another agent's server can take it before ours binds, and a bare
    ping would then pass against THAT server -- this run writing into another run's databases. It is ours only when it
    serves our data directory."""
    for _ in range(seconds):
        if not machine.alive(server.pid):
            print(f"mongod exited on start — see {server.data}/mongod.log:", file=sys.stderr)
            print(log_tail(files, server.data), file=sys.stderr)
            return False
        if shell(server, "db.serverCmdLineOpts().parsed.storage.dbPath") == server.data:
            return True
        machine.sleep(1)
    print(f"no mongod of this run's own answered on :{server.port} within {seconds}s (another server holds the port?)",
          file=sys.stderr)
    return False


def await_primary(server: Server, seconds: int, files: tool_files.Files) -> bool:
    """Change streams and the staging fold's transactions need a primary: without one every suite fails, far from here."""
    shell(server, mongo_local.throwaway_replica_set_initiate(f"127.0.0.1:{server.port}"))
    for _ in range(seconds):
        if shell(server, "rs.status().myState") == "1":
            return True
        machine.sleep(1)
    print(f"mongod on :{server.port} did not become PRIMARY within {seconds}s — see {server.data}/mongod.log",
          file=sys.stderr)
    print(log_tail(files, server.data), file=sys.stderr)
    return False


def start(tag: str, state: str, env: Mapping[str, str], files: tool_files.Files) -> int:
    mongod, mongosh = find_mongod(env), shutil.which("mongosh", path=env.get("PATH"))
    if not mongod:
        print("no mongod on PATH or under /opt/homebrew/opt/mongodb-community* (brew install mongodb-community@7.0)", file=sys.stderr)
        return 1
    if not mongosh:
        print("no mongosh on PATH (brew install mongosh)", file=sys.stderr)
        return 1
    server = spawn(mongod, mongosh, tag)
    files.write_text(state, f"{server.pid} {server.data} {server.port}\n")
    seconds = int(env.get("IT_LOCAL_START_SECONDS") or 60)
    if not (await_ours(server, seconds, files) and await_primary(server, seconds, files)):
        return 1
    version = machine.output([mongod, "--version"])[1].splitlines()[0].split()[-1]
    print(f"==> mongod {version} of this run's own on :{server.port} ({server.data})")
    return 0


def stop(pid: int, data: str, files: tool_files.Files) -> int:
    if pid > 0 and machine.alive(pid):
        machine.send(pid, signal.SIGTERM)
        for _ in range(STOP_SECONDS):
            if not machine.alive(pid):
                break
            machine.sleep(1)
        machine.send(pid, signal.SIGKILL)
    if data:
        files.disk.remove_tree(data)
    return 0


def main(argv: Sequence[str], env: Mapping[str, str], files: tool_files.Files) -> int:
    if len(argv) == 3 and argv[0] == "start":
        return start(argv[1], argv[2], env, files)
    if len(argv) == 3 and argv[0] == "stop":
        return stop(int(argv[1]) if argv[1].isdigit() else 0, argv[2], files)
    print("usage: own_mongod.py start <tag> <state file> | stop <pid> <data dir>", file=sys.stderr)
    return 64


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_files.Files.here()))
