#!/usr/bin/env python3
"""prod_tunnel.ProdTunnel.answers: a mongosh ping that stalls on a half-open tunnel (the port accepts, mongod does not
answer) ends at PING_TIMEOUT as "does not answer", never hangs; a ping that succeeds answers."""
from __future__ import annotations

import io
import os
import socket
import signal
import stat
import subprocess
import sys
import tempfile
import threading
import unittest
from contextlib import redirect_stderr, redirect_stdout
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from mongo import port_probe, prod_tunnel  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402


def no_locks() -> Locks:
    return Locks(InMemoryLockTable())


class AnswersTest(unittest.TestCase):
    def setUp(self) -> None:
        self.listener = socket.socket()
        self.listener.bind(("127.0.0.1", 0))
        self.listener.listen(5)
        self.addCleanup(self.listener.close)
        self.port = str(self.listener.getsockname()[1])
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)

    def tunnel(self, body: str, query: str = "") -> prod_tunnel.ProdTunnel:
        stub = os.path.join(self.dir.name, "mongosh-at")
        with open(stub, "w") as out:
            out.write("#!/bin/sh\n" + body + "\n")
        os.chmod(stub, os.stat(stub).st_mode | stat.S_IXUSR)
        uri = f"mongodb://u:p@127.0.0.1:{self.port}/db{query}"
        return prod_tunnel.ProdTunnel("t", uri, {}, [stub], lambda _s: None, port_probe.SocketProbe(), no_locks())

    def test_a_ping_that_stalls_is_no_answer_not_a_hang(self) -> None:
        tunnel = self.tunnel("exec sleep 30")
        original, prod_tunnel.PING_TIMEOUT = prod_tunnel.PING_TIMEOUT, 1
        self.addCleanup(setattr, prod_tunnel, "PING_TIMEOUT", original)
        self.assertFalse(tunnel.answers())

    def test_a_ping_that_succeeds_answers(self) -> None:
        self.assertTrue(self.tunnel("exit 0").answers())

    def test_the_ping_bounds_server_selection_whatever_the_uris_own_option(self) -> None:
        seen = os.path.join(self.dir.name, "uri")
        self.assertTrue(self.tunnel(f'printf %s "$1" > {seen}', "?serverSelectionTimeoutMS=90000&tls=true").answers())
        with open(seen) as handed:
            self.assertEqual(f"mongodb://u:p@127.0.0.1:{self.port}/db?tls=true&serverSelectionTimeoutMS=3000", handed.read())


class CommandLineTest(unittest.TestCase):
    """What the shell library asks of this file: the URI rewrite and the free-port pick, written once."""

    def run_main(self, argv: list, env: dict, probe: port_probe.PortProbe = port_probe.OpenPorts(set())) -> tuple:
        out, err = io.StringIO(), io.StringIO()
        pin = ["--pin", env["PROD_TUNNEL_PORT"]] if "PROD_TUNNEL_PORT" in env else []
        with redirect_stdout(out), redirect_stderr(err):
            code = prod_tunnel.main(argv[:1] + pin + argv[1:], probe, no_locks())
        return code, out.getvalue(), err.getvalue()

    def test_uri_names_the_pinned_port_and_keeps_the_rest(self) -> None:
        code, out, _ = self.run_main(["uri", "--pid", "7", "mongodb://u:p@10.20.0.13:27017/db?x=1&directConnection=false"],
                                     {"PROD_TUNNEL_PORT": "27555"})
        self.assertEqual((0, "mongodb://u:p@127.0.0.1:27555/db?x=1&directConnection=true\n"), (code, out))

    def test_free_port_is_the_pinned_one_or_the_pids_slot(self) -> None:
        self.assertEqual((0, "27555\n"), self.run_main(["free-port", "--pid", "7"], {"PROD_TUNNEL_PORT": "27555"})[:2])
        code, out, _ = self.run_main(["free-port", "--pid", "5"], {})
        self.assertEqual(0, code)
        self.assertGreaterEqual(int(out), prod_tunnel.PORT_LOW + 5)

    def test_no_free_port_fails_instead_of_naming_27017(self) -> None:
        every_port = {str(port) for port in range(prod_tunnel.PORT_LOW, prod_tunnel.PORT_HIGH)}
        code, out, err = self.run_main(["uri", "--pid", "9", "mongodb://u:p@h:27017/db"], {}, port_probe.OpenPorts(every_port))
        self.assertEqual((1, ""), (code, out))
        self.assertIn("no free local port", err)

    def test_a_bad_command_line_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.run_main(["uri"], {})[0])
        self.assertEqual(64, self.run_main(["uri", "--pid", "9"], {"PROD_TUNNEL_PORT": "1"})[0])


class PortLockTest(unittest.TestCase):
    """THE PORT LOCKS (prod_tunnel.py's header): two callers whose pids share a slot never share a port's forward."""

    def setUp(self) -> None:
        self.table = InMemoryLockTable()
        self.listening: set = set()

    def caller(self) -> Locks:
        return Locks(self.table)

    def tunnel(self, locks: Locks, port: str) -> prod_tunnel.ProdTunnel:
        """A tunnel whose prod always answers (mongosh is `true`) wherever something listens."""
        return prod_tunnel.ProdTunnel("t", f"mongodb://u:p@127.0.0.1:{port}/db", {}, ["true"], lambda _s: None,
                                      port_probe.OpenPorts(self.listening), locks)

    def test_the_pick_passes_over_a_held_port_and_a_listening_one(self) -> None:
        order = ["27100", "27101", "27102", "27103"]
        self.assertEqual("27102", prod_tunnel.first_free(order, {"27100"}.__contains__, {"27101"}.__contains__))
        self.assertIsNone(prod_tunnel.first_free(order[:2], {"27100"}.__contains__, {"27101"}.__contains__))

    def test_two_concurrent_callers_of_one_slot_take_different_ports(self) -> None:
        first = prod_tunnel.take_port({}, 5, port_probe.OpenPorts(self.listening), self.caller())
        second = prod_tunnel.take_port({}, 5 + prod_tunnel.PORT_HIGH - prod_tunnel.PORT_LOW,
                                       port_probe.OpenPorts(self.listening), self.caller())
        self.assertEqual(str(prod_tunnel.PORT_LOW + 5), first)
        self.assertEqual(str(prod_tunnel.PORT_LOW + 6), second)

    def test_a_closed_caller_frees_its_port_for_the_next(self) -> None:
        first = self.caller()
        port = prod_tunnel.take_port({}, 5, port_probe.OpenPorts(self.listening), first)
        assert port is not None
        tunnel = self.tunnel(first, port)
        self.assertTrue(tunnel.claim())
        self.assertTrue(self.caller().busy(port))
        tunnel.close()
        self.assertEqual(port, prod_tunnel.take_port({}, 5, port_probe.OpenPorts(self.listening), self.caller()))

    def test_a_forward_another_caller_holds_is_never_adopted_and_a_pinned_one_is_shared(self) -> None:
        owner = self.caller()
        self.assertTrue(owner.take("27150"))
        self.listening.add("27150")  # the owner's forward, prod answering through it
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            self.assertFalse(self.tunnel(self.caller(), "27150").ensure())
        self.assertIn(":27150 belongs to another caller's prod tunnel (its lock is held)", err.getvalue())
        shared = prod_tunnel.ProdTunnel("t", "mongodb://u:p@127.0.0.1:27150/db", {"PROD_TUNNEL_PORT": "27150"}, ["true"],
                                        lambda _s: None, port_probe.OpenPorts(self.listening), self.caller())
        self.assertTrue(shared.ensure())


class FilePorts:
    """A port answers once the fake ssh has touched its file (or `taken` says it always does): no socket, no nc."""

    def __init__(self, directory: str, taken: tuple = ()) -> None:
        self.directory = directory
        self.taken = taken

    def answers(self, port: str) -> bool:
        return port in self.taken or os.path.exists(os.path.join(self.directory, "open-" + port))


class TunnelledCommandTest(unittest.TestCase):
    """`run` and `with`, on a fake ssh and a fake mongosh: no network, no prod, no real forward."""
    PROD = "mongodb://u:p@10.20.0.13:27017/kinowo?authSource=admin"

    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.bin = os.path.join(self.dir.name, "bin")
        os.mkdir(self.bin)
        self.stub("ssh", f'echo "$*" >> {self.dir.name}/ssh-args\n'
                         f'while [ "$1" != -L ]; do shift; done; touch {self.dir.name}/open-"${{2%%:*}}"\nexec sleep 30')
        self.stub("mongosh", "exit 0")
        patched = mock.patch.dict(os.environ, {"PATH": self.bin + os.pathsep + os.environ["PATH"]})
        patched.start()
        self.addCleanup(patched.stop)

    def stub(self, name: str, body: str) -> None:
        path = os.path.join(self.bin, name)
        with open(path, "w") as f:
            f.write("#!/bin/sh\n" + body + "\n")
        os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)

    def invoke(self, argv: list, env: dict, taken: tuple = ()) -> tuple:
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = prod_tunnel.main(argv, FilePorts(self.dir.name, taken), no_locks(),
                                    {"PROD_TUNNEL_PORT": "27555", **env}, self.settle)
        return code, out.getvalue(), err.getvalue()

    @staticmethod
    def settle(_seconds: str) -> None:
        """The tunnel's one-second pause, shortened: it polls at most 30 times, which bounds the wait at 6 s, loaded machine included."""
        threading.Event().wait(0.2)

    def read(self, name: str) -> str:
        with open(os.path.join(self.dir.name, name)) as f:
            return f.read()

    def seen(self) -> list:
        return ["sh", "-c", f'printf "%s|%s|%s" "$V" "${prod_tunnel.CALLER_URI}-gone" "$PROD_TUNNEL_PORT" > {self.dir.name}/seen; exit 3']

    def test_run_gives_the_command_a_tunnel_of_its_own_and_its_status_back(self) -> None:
        code, out, err = self.invoke(["run", "t", "V", *self.seen()], {prod_tunnel.CALLER_URI: self.PROD})
        self.assertEqual((3, ""), (code, err))
        self.assertIn("opening ssh tunnel to prod Mongo (root@178.105.221.61) on :27555", out)
        self.assertEqual("mongodb://u:p@127.0.0.1:27555/kinowo?authSource=admin&directConnection=true|-gone|27555", self.read("seen"))
        args = self.read("ssh-args")
        self.assertIn("-L 27555:127.0.0.1:27017", args)
        for option in ("ControlMaster=no", "ControlPath=none", "BatchMode=yes", "ExitOnForwardFailure=yes"):
            self.assertIn("-o " + option, args)

    def test_the_target_is_the_environments_when_set(self) -> None:
        self.invoke(["run", "t", "V", "true"], {prod_tunnel.CALLER_URI: self.PROD, "KINOWO_MONGO_SSH": "root@rescue"})
        self.assertTrue(self.read("ssh-args").rstrip().endswith("root@rescue"))

    def test_an_ssh_that_exits_at_once_is_reported_with_its_code(self) -> None:
        self.stub("ssh", "exit 255")
        code, _out, err = self.invoke(["run", "t", "V", "true"], {prod_tunnel.CALLER_URI: self.PROD})
        self.assertEqual(1, code)
        self.assertIn("ssh to root@178.105.221.61 exited (code 255) before prod answered", err)
        self.assertIn("prod Mongo unreachable", err)

    def test_a_port_held_with_a_dead_backend_is_never_ssh_d_over(self) -> None:
        self.stub("mongosh", "exit 1")
        code, _out, err = self.invoke(["run", "t", "V", "true"], {prod_tunnel.CALLER_URI: self.PROD}, taken=("27555",))
        self.assertEqual(1, code)
        self.assertIn(":27555 is held by another process but prod does NOT answer through it.", err)
        self.assertFalse(os.path.exists(os.path.join(self.dir.name, "ssh-args")))

    def test_with_both_puts_both_uris_on_one_tunnel_and_its_lines_on_stderr(self) -> None:
        root = "mongodb://r:p@10.20.0.13:27017/admin"
        env = {"MONGODB_URI": self.PROD, "MONGO_ROOT_URI": root}
        show = f'printf "%s %s %s" "$MONGODB_URI" "$MONGO_ROOT_URI" "$MONGODB_DB" > {self.dir.name}/seen'
        code, out, err = self.invoke(["with", "--both", "sh", "-c", show], env)
        self.assertEqual((0, ""), (code, out))
        self.assertIn("opening ssh tunnel", err)
        self.assertEqual("mongodb://u:p@127.0.0.1:27555/kinowo?authSource=admin&directConnection=true "
                         "mongodb://r:p@127.0.0.1:27555/admin?directConnection=true kinowo", self.read("seen"))
        self.assertEqual(1, self.read("ssh-args").count("\n"))

    def test_a_term_while_the_tunnel_opens_closes_the_ssh_it_started(self) -> None:
        """The shell tool trapped EXIT INT TERM; a default TERM would end this process without its `finally`."""
        self.stub("nc", "exit 1")
        self.stub("mongosh", "exit 1")  # prod never answers: ensure() keeps polling the opening tunnel
        self.stub("ssh", f'echo $$ > {self.dir.name}/ssh-pid\nexec sleep 30')
        env = {**os.environ, "PROD_TUNNEL_PORT": "27555", "KINOWO_PROD_TUNNEL_URI": self.PROD}
        tool = subprocess.Popen([sys.executable, "-B", prod_tunnel.__file__, "run", "t", "V", "true"], env=env,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.addCleanup(tool.kill)
        for _ in range(100):
            if os.path.exists(os.path.join(self.dir.name, "ssh-pid")) and self.read("ssh-pid").strip():
                break
            threading.Event().wait(0.1)
        ssh_pid = int(self.read("ssh-pid"))
        tool.terminate()
        tool.wait(timeout=10)
        for _ in range(50):
            try:
                os.kill(ssh_pid, 0)
            except ProcessLookupError:
                return
            threading.Event().wait(0.1)
        os.kill(ssh_pid, signal.SIGKILL)
        self.fail("the ssh the tool started outlived its TERM")

    def test_a_command_that_is_not_there_is_a_127(self) -> None:
        self.assertEqual(127, self.invoke(["with", "no-such-command-here"], {"MONGODB_URI": self.PROD})[0])

    def test_a_missing_uri_or_command_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.invoke(["run", "t", "V", "true"], {})[0])
        self.assertEqual(64, self.invoke(["with", "true"], {})[0])
        self.assertEqual(64, self.invoke(["with", "--root"], {"MONGO_ROOT_URI": self.PROD})[0])



class PingUriTest(unittest.TestCase):
    def test_a_uri_without_a_selection_bound_gets_one_after_its_query_mark(self) -> None:
        self.assertEqual("mongodb://h/db?serverSelectionTimeoutMS=3000", prod_tunnel.ping_uri("mongodb://h/db"))
        self.assertEqual("mongodb://h/db?tls=true&serverSelectionTimeoutMS=3000", prod_tunnel.ping_uri("mongodb://h/db?tls=true"))

    def test_its_own_bound_is_replaced_not_doubled(self) -> None:
        self.assertEqual("mongodb://h/db?tls=true&serverSelectionTimeoutMS=3000",
                         prod_tunnel.ping_uri("mongodb://h/db?serverSelectionTimeoutMS=90000&tls=true"))

class TunnelDecisionsTest(unittest.TestCase):
    def setUp(self) -> None:
        sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
        from mongo import prod_tunnel
        self.tunnel = prod_tunnel

    def test_the_child_gets_defaults_under_what_it_inherits_less_the_stripped_over_the_exports(self) -> None:
        plan = self.tunnel.Plan("t", {"URI": "mongodb://h:1/db"}, ["cmd"], "hint", strip=["DROP"], defaults={"A": "d", "B": "d"})
        exports = self.tunnel.tunnel_exports(plan, "28000")
        self.assertEqual(["URI"], list(exports))
        env = self.tunnel.child_environment(plan, {"B": "inherited", "DROP": "x", "URI": "old"}, exports, "28000")
        self.assertEqual("d", env["A"])
        self.assertEqual("inherited", env["B"])
        self.assertNotIn("DROP", env)
        self.assertEqual("28000", env["PROD_TUNNEL_PORT"])
        self.assertEqual(exports["URI"], env["URI"])

    def test_a_command_that_is_missing_exits_127_and_one_that_will_not_run_126(self) -> None:
        self.assertEqual(127, self.tunnel.exit_status_of(FileNotFoundError(2, "no")))
        self.assertEqual(126, self.tunnel.exit_status_of(PermissionError(13, "denied")))

    def test_the_tunnels_lines_go_to_stderr_only_when_the_plan_keeps_stdout_for_the_command(self) -> None:
        class Speaking:
            port = "28000"

            def ensure(self) -> bool:
                print("tunnel line")
                return False

        for quiet, stdout, stderr in ((True, "", "tunnel line\nhint\n"), (False, "tunnel line\n", "hint\n")):
            plan = self.tunnel.Plan("t", {}, [], "hint", lines_to_stderr=quiet)
            with redirect_stdout(io.StringIO()) as out, redirect_stderr(io.StringIO()) as err:
                self.assertEqual(1, self.tunnel.run_through(plan, Speaking(), {}, {}))  # type: ignore[arg-type]
            self.assertEqual((stdout, stderr), (out.getvalue(), err.getvalue()))


if __name__ == "__main__":
    unittest.main()
