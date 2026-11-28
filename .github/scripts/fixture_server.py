#!/usr/bin/env python3
"""Boot FixtureServerMain in the background, wait for the port it writes, and RELAUNCH it if it exits before writing one.

  fixture-server.sh launch <state-dir> <command...>   start it, return at once
  fixture-server.sh await  <state-dir>                block until <state-dir>/port exists
  fixture-server.sh stop   <state-dir>                kill whichever launch is current

`launch` and `await` are separate so a row can start the ~100s sbt boot first and install Node + browsers while it runs.
Everything the two share lives in <state-dir>: `cmd` (the command, one argument per line), `pid` (the CURRENT launch -- a
relaunch replaces it, which is why `stop` reads it rather than a pid captured at launch time), `attempt`, `log`
(appended across launches, so a failure prints every attempt) and `port`, which the command itself must write -- pass
`<state-dir>/port` into it.

The relaunch is the point. On 2026-09-06 one WebKit shard's sbt launcher hit a `Connection timed out` fetching a boot jar
from Maven Central -- a blip its 19 sibling shards, fetching the same jar at the same moment, did not see -- and exited
within seconds. The inline wait loop this replaced only ever looked for the port file, so it sat out its whole 600s
ceiling on a process that was already dead, then failed the run. Now a launch that exits without a port is noticed on the
next poll and started again; a transient blip costs one boot, and a server that genuinely cannot start still fails, after
FIXTURE_BOOT_ATTEMPTS launches or at the ceiling, whichever is first. The ceiling (FIXTURE_BOOT_CEILING_SECONDS, 600) is
wall-clock from `await`, never extended by a relaunch, so a deterministic failure such as a compile error is bounded
exactly as it was; FIXTURE_POLL_SECONDS (2) is the pause between looks.

A server is started from a shell that backgrounds it and exits, so it is reparented to init the moment `start` returns and
a dead one is reaped there -- a zombie child of THIS process would still answer a liveness probe, and `await` would wait
on a corpse.
Tests: .github/scripts/fixture_server_test.py (and worker's FixtureServerBootSpec, which runs this through its .sh name)."""
from __future__ import annotations

import os
import signal
import sys
from dataclasses import dataclass
from typing import Callable, List, Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402

USAGE = "usage: fixture-server.sh launch|await|stop <state-dir> [command...]"
# `sh -c` body: the command in the background, its pid recorded, its output appended to the log, stdin closed
BACKGROUND = 'log=$1 pidfile=$2; shift 2; nohup "$@" >>"$log" 2>&1 </dev/null & echo $! >"$pidfile"'


class Server:
    """One state directory: where a boot's command, pid, attempt, log and port live."""

    def __init__(self, files: tool_files.Files, state: str, pause: Callable[[float], None],
                 clock: Callable[[], float]) -> None:
        self.files, self.state, self.pause, self.clock = files, state, pause, clock

    def at(self, name: str) -> str:
        return os.path.join(self.state, name)

    def text(self, name: str) -> str:
        return self.files.read_text_or(self.at(name), "").strip()

    def start(self, command: Sequence[str]) -> None:
        self.files.append_text(self.at("log"), f"==> launch {self.text('attempt')}: {' '.join(command)}\n")
        machine.status(["sh", "-c", BACKGROUND, "sh", self.at("log"), self.at("pid"), *command])

    def alive(self) -> bool:
        pid = self.text("pid")
        return pid.isdigit() and machine.alive(int(pid))

    def port(self) -> str:
        return self.text("port")


def launch(server: Server, command: Sequence[str]) -> int:
    if not command:
        print("fixture-server.sh launch: no command given", file=sys.stderr)
        return 2
    server.files.make_directories(server.state)
    for name in ("port", "log", "pid"):
        server.files.remove(server.at(name))
    server.files.write_text(server.at("cmd"), "".join(f"{word}\n" for word in command))
    server.files.write_text(server.at("attempt"), "1\n")
    server.start(command)
    return 0


def fail(server: Server, why: str) -> int:
    print(f"::error::{why}; log:")
    print(server.files.read_text_or(server.at("log"), ""), end="")
    return 1


def relaunch(server: Server, command: Sequence[str], attempts: int, poll: float) -> int:
    """Start a launch that died again, or 1 (said, with the log) once `attempts` launches have."""
    attempt = int(server.text("attempt") or 0)
    if attempt >= attempts:
        return fail(server, f"FixtureServerMain exited before writing a port on all {attempt} launches")
    print(f"FixtureServerMain exited before writing a port; relaunching ({attempt + 1} of {attempts})")
    server.files.write_text(server.at("attempt"), f"{attempt + 1}\n")
    server.pause(poll)
    server.start(command)
    return -1


@dataclass(frozen=True)
class Limits:
    ceiling: float
    attempts: int
    poll: float

    @classmethod
    def of(cls, env: Mapping[str, str]) -> "Limits":
        return cls(float(env.get("FIXTURE_BOOT_CEILING_SECONDS") or 600), int(env.get("FIXTURE_BOOT_ATTEMPTS") or 3),
                   float(env.get("FIXTURE_POLL_SECONDS") or 2))


def step(server: Server, command: Sequence[str], limits: Limits, deadline: float) -> int:
    """One look: 0 when the port is there, 1 when the boot is given up on, -1 to look again after a pause."""
    if server.port():
        print(f"fixture server listening on port {server.port()} (launch {server.text('attempt')})")
        return 0
    if not server.alive():
        return relaunch(server, command, limits.attempts, limits.poll)
    if server.clock() >= deadline:
        return fail(server, f"FixtureServerMain didn't write a port within {limits.ceiling:g}s")
    return -1


def wait_for_port(server: Server, env: Mapping[str, str]) -> int:
    limits = Limits.of(env)
    command: List[str] = server.files.read_text(server.at("cmd")).splitlines()
    deadline = server.clock() + limits.ceiling
    while (code := step(server, command, limits, deadline)) < 0:
        if server.alive():
            server.pause(limits.poll)
    return code


def stop(server: Server) -> int:
    pid = server.text("pid")
    if pid.isdigit():
        machine.send(int(pid), signal.SIGTERM)
    return 0


def main(argv: Sequence[str], env: Mapping[str, str], files: tool_files.Files) -> int:
    if len(argv) < 2:
        print(USAGE, file=sys.stderr)
        return 1
    mode, server = argv[0], Server(files, argv[1], machine.sleep, machine.monotonic)
    if mode == "launch":
        return launch(server, argv[2:])
    if mode == "await":
        if not files.is_file(server.at("cmd")):
            print(f"fixture-server.sh await: nothing launched in {server.state}", file=sys.stderr)
            return 2
        return wait_for_port(server, env)
    if mode == "stop":
        return stop(server)
    print(f"fixture-server.sh: unknown mode '{mode}' (launch|await|stop)", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), tool_files.Files.here()))
