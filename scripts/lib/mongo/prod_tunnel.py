#!/usr/bin/env python3
"""HOW A LAPTOP REACHES PROD MONGO (scripts/lib; CLAUDE.md, "Injected effects"): the tool scripts/local-mirror/prod-tunnel.sh
was, migrated. Why an ssh forward (not a remote dump), why 127.0.0.1 on the far side, why a port of each caller's own, why
an authenticated ping and not a TCP probe, and why each ssh option: the frozen shell, scripts/local-mirror/prod-tunnel.sh-legacy,
says, in its header. Its callers (with-prod-mongo.sh, identity_capture.py, identity_calibrate.py, the mirror) use this file.

  tunnel_uri(uri, port)    the laptop's view of a prod URI: 127.0.0.1:<port>, directConnection=true, the rest kept
  free_port(env, pid, probe)   PROD_TUNNEL_PORT, else the first port nothing accepts on (`probe`) from a pid-derived start
  ProdTunnel(tag, probe_uri, env, mongosh_at, pause, probe)   .answers(), .ensure(), .close(), .alive(): ONE caller's forward

The command line (prod-tunnel.sh's two stateless functions call the first two; the secrets stay out of argv):
  prod_tunnel.py uri --pid <caller's pid> [--pin $PROD_TUNNEL_PORT] <prod uri>   the laptop's URI (exit 1, nothing printed: no free port)
  prod_tunnel.py free-port --pid <caller's pid>        the port the caller's tunnel binds (exit 1: none free)
  KINOWO_PROD_TUNNEL_URI=<prod uri> prod_tunnel.py run <tag> <VAR> <command...>
        <command> with VAR set to the prod URI's tunnel form, the tunnel ours for its length and closed after; its status,
        or 1 (nothing run) when prod does not answer; the prod URI itself is not in the command's environment
  prod_tunnel.py with [--root | --both] <command...>
        with-prod-mongo.sh's tail: MONGODB_URI (--root: MONGO_ROOT_URI; --both: both, over one tunnel) is read from the
        environment and handed to <command> in tunnel form, MONGODB_DB defaulting to kinowo; the tunnel's own lines on stderr
"""
from __future__ import annotations

import os
import re
import signal
import subprocess
import sys
import time
from contextlib import redirect_stdout
from dataclasses import dataclass, field
from types import FrameType
from typing import Callable, Dict, List, Mapping, Optional, Tuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from mongo import port_probe  # noqa: E402

DEFAULT_TARGET = "root@178.105.221.61"  # mongo-1's public address (infra/nix/hosts/mongo-1/default.nix)
PORT_LOW, PORT_HIGH, PORT_TRIES = 27100, 27900, 200
SSH_OPTIONS = ["-o", "ExitOnForwardFailure=yes", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10",
               "-o", "ServerAliveInterval=15", "-o", "ServerAliveCountMax=3",
               "-o", "ControlMaster=no", "-o", "ControlPath=none"]
PING_TIMEOUT = 15  # seconds: serverSelectionTimeoutMS bounds the connect, not a mongod that stalls after it
URI_PORT = re.compile(r"^mongodb://([^@/]*@)?127\.0\.0\.1:([0-9]+)")


def tunnel_uri(uri: str, port: str) -> str:
    rest = uri.split("://", 1)[1] if "://" in uri else uri
    creds = ""
    if "@" in rest:
        user, rest = rest.split("@", 1)
        creds = user + "@"
    cut = re.search(r"[/?]", rest)
    tail = rest[cut.start():] if cut else ""
    if not tail.startswith("/"):
        tail = "/" + tail
    query = ""
    if "?" in tail:
        tail, query = tail.split("?", 1)
        query = "&".join(p for p in query.split("&") if not p.startswith("directConnection="))
    return f"mongodb://{creds}127.0.0.1:{port}{tail}?{query + '&' if query else ''}directConnection=true"


def free_port(env: Mapping[str, str], pid: int, probe: port_probe.PortProbe) -> Optional[str]:
    if env.get("PROD_TUNNEL_PORT"):
        return env["PROD_TUNNEL_PORT"]
    port = PORT_LOW + pid % (PORT_HIGH - PORT_LOW)
    for _ in range(PORT_TRIES):
        if not probe.answers(str(port)):
            return str(port)
        port = port + 1 if port + 1 < PORT_HIGH else PORT_LOW
    return None


def target(env: Mapping[str, str]) -> str:
    return env.get("KINOWO_MONGO_SSH") or DEFAULT_TARGET


def shell_status(code: int) -> int:
    """A child's exit status as a shell reports it: a signal N is 128+N."""
    return code if code >= 0 else 128 - code


class ProdTunnel:
    """One caller's forward. `mongosh_at` is the argv prefix that runs mongosh at a URI (mongosh-at.sh); `pause`
    waits the seconds given; `probe`
    says whether a local port is taken."""

    def __init__(self, tag: str, probe_uri: str, env: Mapping[str, str], mongosh_at: List[str],
                 pause: Callable[[str], None], probe: port_probe.PortProbe) -> None:
        self.tag = tag
        self.probe_uri = probe_uri
        self.env = env
        self.mongosh_at = mongosh_at
        self.pause = pause
        self.probe = probe
        self.ssh: Optional[subprocess.Popen[bytes]] = None
        self.port = ""

    def say(self, text: str) -> None:
        print(f"[{self.tag}] {text}", flush=True)

    def warn(self, text: str) -> None:
        print(f"[{self.tag}] {text}", file=sys.stderr, flush=True)

    def current_port(self) -> Optional[str]:
        if self.env.get("PROD_TUNNEL_PORT"):
            return self.env["PROD_TUNNEL_PORT"]
        found = URI_PORT.match(self.probe_uri)
        return found.group(2) if found else free_port(self.env, os.getpid(), self.probe)

    def answers(self) -> bool:
        if not self.probe.answers(self.current_port() or "27017"):
            return False
        if not self.probe_uri:
            return True  # nothing to authenticate with; TCP is all we have
        probe = re.sub(r"[?&]serverSelectionTimeoutMS=[0-9]+", "", self.probe_uri)
        probe += ("&" if "?" in probe else "?") + "serverSelectionTimeoutMS=3000"
        try:
            done = subprocess.run([*self.mongosh_at, probe, "--quiet", "--eval", "db.adminCommand({ping:1})"],
                                  stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                                  timeout=PING_TIMEOUT)
        except subprocess.TimeoutExpired:
            return False  # a half-open tunnel: ssh up, mongod stalled
        return done.returncode == 0

    def alive(self) -> bool:
        return self.ssh is not None and self.ssh.poll() is None

    def ensure(self) -> bool:
        """Up if prod answers, ours if we open it: True when prod answers through 127.0.0.1:<port>. Never raises."""
        port = self.current_port()
        if port is None:
            self.warn(f"no free local port in {PORT_LOW}-{PORT_HIGH - 1} for the prod tunnel")
            return False
        self.port = port
        if self.answers():
            return True
        if self.ssh is not None:
            self.say("tunnel to prod Mongo is down — restarting it")
            self.close()
        elif self.probe.answers(port):
            self.warn(f":{port} is held by another process but prod does NOT answer through it.")
            self.warn(f"Find the holder with 'lsof -nP -iTCP:{port} -sTCP:LISTEN' and stop that one pid yourself,")
            self.warn("or unset PROD_TUNNEL_PORT to take a free port.")
            return False
        return self.open(port)

    def open(self, port: str) -> bool:
        where = target(self.env)
        self.say(f"opening ssh tunnel to prod Mongo ({where}) on :{port}")
        self.ssh = subprocess.Popen(["ssh", "-N", "-L", f"{port}:127.0.0.1:27017", *SSH_OPTIONS, where],
                                    stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        for _ in range(30):
            if self.answers():
                return True
            code = self.ssh.poll()
            if code is not None:
                self.ssh = None
                self.warn(f"ssh to {where} exited (code {shell_status(code)}) before prod answered — 255 is a "
                          "connection or login failure")
                return False
            self.pause("1")
        self.warn(f"prod Mongo did not answer via {where} within 30s")
        return False

    def close(self) -> None:
        """Ends ONLY a forward we started; safe to call more than once."""
        ssh, self.ssh = self.ssh, None
        if ssh is None:
            return
        ssh.terminate()
        try:
            ssh.wait(timeout=5)
        except subprocess.TimeoutExpired:
            ssh.kill()
            ssh.wait()


CALLER_URI = "KINOWO_PROD_TUNNEL_URI"  # `run`'s prod URI: in the environment, never argv
MONGOSH_AT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "local-mirror", "mongosh-at.sh")


@dataclass(frozen=True)
class Plan:
    """One tunnelled command: `uris` are the prod URIs (the first is the health probe's) each exported, in tunnel form, under
    its name; `strip` names what the command must not inherit; `hint` is said when prod does not answer."""
    tag: str
    uris: Dict[str, str]
    command: List[str]
    hint: str
    strip: List[str] = field(default_factory=list)
    defaults: Dict[str, str] = field(default_factory=dict)
    lines_to_stderr: bool = False


def run_plan(args: List[str], env: Mapping[str, str]) -> Optional[Plan]:
    if len(args) < 3 or not env.get(CALLER_URI):
        return None
    tag, var = args[0], args[1]
    return Plan(tag, {var: env[CALLER_URI]}, args[2:],
                f"[{tag}] prod Mongo unreachable — can you 'ssh' to the mongo host? (see prod-tunnel.sh)", strip=[CALLER_URI])


def with_plan(args: List[str], env: Mapping[str, str]) -> Optional[Plan]:
    flag = args[0] if args and args[0] in ("--root", "--both") else ""
    command = args[1:] if flag else args
    keys = {"--root": ["MONGO_ROOT_URI"], "--both": ["MONGODB_URI", "MONGO_ROOT_URI"]}.get(flag, ["MONGODB_URI"])
    if not command or not all(env.get(key) for key in keys):
        return None
    uris = {"MONGODB_URI": env[keys[0]], **({"MONGO_ROOT_URI": env[keys[1]]} if len(keys) > 1 else {})}
    return Plan("with-prod-mongo", uris, command,
                "[with-prod-mongo] prod Mongo unreachable — can you 'ssh' to the mongo host? (see local-mirror/prod-tunnel.sh)",
                defaults={"MONGODB_DB": env.get("MONGODB_DB") or "kinowo"}, lines_to_stderr=True)


def execute(command: List[str], env: Mapping[str, str]) -> int:
    """The command as a child, a TERM sent to us passed on to it; its status as a shell reports it."""
    try:
        child = subprocess.Popen(command, env=dict(env))
    except OSError as failure:
        print(f"{command[0]}: {failure.strerror}", file=sys.stderr)
        return 127 if isinstance(failure, FileNotFoundError) else 126

    def pass_term(signum: int, _frame: Optional[FrameType]) -> None:
        child.send_signal(signum)

    def ignore(_signum: int, _frame: Optional[FrameType]) -> None:
        """The terminal's own INT reaches the child as well."""

    held = [(signal.SIGTERM, signal.signal(signal.SIGTERM, pass_term)), (signal.SIGINT, signal.signal(signal.SIGINT, ignore))]
    try:
        return shell_status(child.wait())
    finally:
        for number, handler in held:
            signal.signal(number, handler)


def serve(plan: Plan, probe: port_probe.PortProbe, env: Mapping[str, str], pause: Callable[[str], None]) -> int:
    port = free_port(env, os.getpid(), probe)
    if port is None:
        print(f"[{plan.tag}] no free local port in {PORT_LOW}-{PORT_HIGH - 1} for the prod tunnel", file=sys.stderr)
        return 1
    exports = {var: tunnel_uri(uri, port) for var, uri in plan.uris.items()}
    tunnel = ProdTunnel(plan.tag, next(iter(exports.values())), env, [MONGOSH_AT], pause, probe)
    before = signal.signal(signal.SIGTERM, lambda signum, _frame: sys.exit(128 + signum))  # the `finally` runs on TERM
    try:
        with redirect_stdout(sys.stderr if plan.lines_to_stderr else sys.stdout):
            answered = tunnel.ensure()
        if not answered:
            print(plan.hint, file=sys.stderr)
            return 1
        inherited = {key: value for key, value in env.items() if key not in plan.strip}
        return execute(plan.command, {**plan.defaults, **inherited, **exports, "PROD_TUNNEL_PORT": tunnel.port})
    finally:
        tunnel.close()
        signal.signal(signal.SIGTERM, before)


def pure_main(argv: List[str], probe: port_probe.PortProbe) -> int:
    """`uri --pid N [--pin PORT] <prod uri>` or `free-port --pid N [--pin PORT]`: what the shell library asks of this
    file (see the header); --pin is its $PROD_TUNNEL_PORT, when set."""
    rest = argv[1:]
    pinned = {}
    if "--pin" in rest and rest.index("--pin") + 1 < len(rest):
        at = rest.index("--pin")
        pinned = {"PROD_TUNNEL_PORT": rest[at + 1]}
        rest = rest[:at] + rest[at + 2:]
    if len(rest) < 2 or argv[0] not in ("uri", "free-port") or rest[0] != "--pid" or not rest[1].isdigit():
        print("usage: prod_tunnel.py uri --pid N [--pin PORT] <prod uri> | free-port --pid N [--pin PORT]", file=sys.stderr)
        return 64
    port = free_port(pinned, int(rest[1]), probe)
    if port is None:
        print(f"no free local port in {PORT_LOW}-{PORT_HIGH - 1} for the prod tunnel", file=sys.stderr)
        return 1
    if argv[0] == "free-port":
        print(port)
    elif len(rest) == 3:
        print(tunnel_uri(rest[2], port))
    else:
        print("usage: prod_tunnel.py uri --pid N [--pin PORT] <prod uri>", file=sys.stderr)
        return 64
    return 0


def run_command(python: str, tag: str, var: str, prod_uri: str, command: List[str],
                env: Mapping[str, str]) -> Tuple[List[str], Dict[str, str]]:
    """What a Python tool executes to run `command` under a tunnel of its own (the `run` command): the argv, and the
    environment carrying the prod URI, which stays out of argv."""
    return [python, "-B", os.path.abspath(__file__), "run", tag, var, *command], {**env, CALLER_URI: prod_uri}


USAGE = "usage: prod_tunnel.py uri|free-port ... | run <tag> <VAR> <command...> | with [--root | --both] <command...>"


def main(argv: List[str], probe: port_probe.PortProbe, env: Optional[Mapping[str, str]] = None,
         pause: Optional[Callable[[str], None]] = None) -> int:
    if argv[:1] not in (["run"], ["with"]):
        return pure_main(argv, probe)
    environment = env or {}
    plan = (run_plan if argv[0] == "run" else with_plan)(argv[1:], environment)
    if plan is None:
        print(USAGE, file=sys.stderr)
        return 64
    return serve(plan, probe, environment, pause or (lambda _seconds: None))


if __name__ == "__main__":
    tunnelled = sys.argv[1:2] in (["run"], ["with"])
    sys.exit(main(sys.argv[1:], port_probe.NcProbe() if tunnelled else port_probe.SocketProbe(), dict(os.environ),
                  lambda seconds: time.sleep(float(seconds))))
