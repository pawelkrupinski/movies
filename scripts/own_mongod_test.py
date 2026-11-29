#!/usr/bin/env python3
"""scripts/own_mongod.py, black-box (cli_harness): `run <tag> -- <command...>` (a single-node replica set on a free port,
its data in a temporary directory, the variables the command reads, the server ended and its data removed however the
command ends) and `start <tag> <state file>` / `stop <pid> <data dir>` (the halves a caller may drive itself), against a
fake mongod (a process that stays up) and a fake mongosh (answering the data directory, the initiation and the state). No
real MongoDB. Run: python3 scripts/own_mongod_test.py"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

MONGOD = """
if argv == ["--version"]:
    out("db version v7.0.14")
    exit(0)
if env.get("STUB_MONGOD_EXIT"):
    exit(1)
opts = dict(zip(argv[::2], argv[1::2]))
os.makedirs(env["STUB_STATE"], exist_ok=True)
with open(os.path.join(env["STUB_STATE"], opts["--port"]), "w") as f:
    f.write(opts["--dbpath"])
with open(opts["--logpath"], "w") as f:
    f.write("fake mongod log\\n")
with open(os.path.join(env["STUB_STATE"], "pids"), "a") as f:
    f.write(str(os.getpid()) + "\\n")
import signal
while True:
    signal.pause()
"""
MONGOSH = """
import re
uri = [a for a in argv if a.startswith("mongodb://")][0]
port = re.search(r":(\\d+)/", uri).group(1)
expression = argv[argv.index("--eval") + 1]
state = env["STUB_STATE"]
if expression.startswith("db.serverCmdLineOpts"):
    out(env.get("STUB_OTHER_SERVER") or open(os.path.join(state, port)).read())
elif expression.startswith("rs.initiate"):
    open(os.path.join(state, "initiate"), "w").write(expression)
elif expression.startswith("rs.status"):
    out("2" if env.get("STUB_NEVER_PRIMARY") else "1")
"""
SCRIPT = """
echo "vars: ${OWN_MONGOD_URI-} ${OWN_MONGOD_PORT-} ${OWN_MONGOD_DATA-} ${OWN_MONGOD_PID-}"
echo "data: $([ -d "$OWN_MONGOD_DATA" ] && echo present || echo absent)"
echo "server: $(kill -0 "$OWN_MONGOD_PID" 2>/dev/null && echo up || echo down)"
exit 5
"""


class OwnMongodTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts/own_mongod.py")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("mongod", MONGOD)
        self.fakes.program("mongosh", MONGOSH)
        self.state = self.path("state")
        self.addCleanup(self.end_servers)

    def end_servers(self) -> None:
        if os.path.exists(os.path.join(self.state, "pids")):
            with open(os.path.join(self.state, "pids")) as handle:
                pids = handle.read().split()
            for pid in pids:
                try:
                    os.kill(int(pid), signal.SIGKILL)
                except OSError:
                    pass

    def source(self, script: str = SCRIPT, path: Optional[str] = None, **env: str) -> cli_harness.Done:
        return self.run_tool("run", "t", "--", "bash", "-c", script,
                             env={"STUB_STATE": self.state, "IT_LOCAL_START_SECONDS": "3",
                                  **({"PATH": path} if path else {}), **env})

    def left_over(self) -> int:
        return len([n for n in os.listdir(self.work) if "kinowo-t-mongo" in n])

    def lines(self, done: cli_harness.Done) -> List[str]:
        return done.stdout.splitlines()

    def test_run_gives_the_command_its_own_replica_set_and_removes_it_after_whatever_its_status(self) -> None:
        done = self.source()
        self.assertEqual(5, done.code, done.output)
        lines = self.lines(done)
        fields = [w for w in lines if w.startswith("vars: ")][0].split()
        port, data, pid = fields[2], fields[3], int(fields[4])
        self.assertIn(f"vars: mongodb://127.0.0.1:{port}/?directConnection=true {port} {data} {pid}", lines)
        self.assertIn(f"==> mongod v7.0.14 of this run's own on :{port} ({data})", lines)
        self.assertIn("data: present", lines)
        self.assertIn("server: up", lines)
        self.assertFalse(os.path.exists(data))
        self.assertEqual(0, self.left_over())
        argv = self.fakes.calls("mongod")[0]
        self.assertEqual(["--replSet", "rs0", "--bind_ip", "127.0.0.1", "--port", port, "--dbpath", data,
                          "--wiredTigerCacheSizeGB", "1", "--logpath", f"{data}/mongod.log"], argv)
        with open(os.path.join(self.state, "initiate")) as handle:
            initiate = handle.read()
        self.assertEqual(f"rs.initiate({{_id: 'rs0', writeConcernMajorityJournalDefault: false, members: [{{_id: 0, host: '127.0.0.1:{port}'}}]}})", initiate)
        with open(os.path.join(self.state, "pids")) as handle:
            self.assertFalse(cli_harness.alive(int(handle.read().split()[0])))

    def test_a_term_is_passed_to_the_command_and_the_server_still_ended_and_its_data_removed(self) -> None:
        ready = self.path("ready")
        argv = [self.TOOL, "run", "t", "--", "bash", "-c", f'touch "{ready}"; exec sleep 60']
        child = subprocess.Popen(argv, env=self.env({"STUB_STATE": self.state, "IT_LOCAL_START_SECONDS": "3"}),
                                 cwd=self.work, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        self.addCleanup(lambda: child.poll() is None and child.kill())
        for _ in range(200):
            if os.path.exists(ready):
                break
            time.sleep(0.05)
        self.assertTrue(os.path.exists(ready), "the command never started")
        child.send_signal(signal.SIGTERM)
        out, _ = child.communicate(timeout=30)
        self.assertEqual(143, child.returncode, out)
        with open(os.path.join(self.state, "pids")) as handle:
            self.assertFalse(cli_harness.alive(int(handle.read().split()[0])))
        self.assertEqual(0, self.left_over())

    def test_start_writes_the_state_file_and_stop_removes_the_server_and_its_data(self) -> None:
        state_file = self.path("state-file")
        done = self.run_tool("start", "t", state_file, env={"STUB_STATE": self.state, "IT_LOCAL_START_SECONDS": "3"})
        self.assertEqual(0, done.code, done.output)
        with open(state_file) as handle:
            pid, data, port = handle.read().split()
        self.assertIn(f"==> mongod v7.0.14 of this run's own on :{port} ({data})", done.stdout)
        self.assertTrue(os.path.isdir(data))
        stopped = self.run_tool("stop", pid, data)
        self.assertEqual(0, stopped.code, stopped.output)
        self.assertFalse(os.path.exists(data))
        self.assertFalse(cli_harness.alive(int(pid)))
        self.assertEqual(0, self.run_tool("stop", pid, data).code, "safe twice")

    def test_a_mongod_that_exits_on_start_is_reported_with_its_log_and_nothing_is_left(self) -> None:
        done = self.source(STUB_MONGOD_EXIT="1")
        self.assertEqual(1, done.code)
        self.assertIn("mongod exited on start — see ", done.stderr)
        self.assertNotIn("vars: ", done.stdout)
        self.assertEqual(0, self.left_over())

    def test_a_server_that_never_becomes_primary_fails_naming_the_log_and_the_command_never_runs(self) -> None:
        done = self.source(STUB_NEVER_PRIMARY="1", IT_LOCAL_START_SECONDS="2")
        self.assertEqual(1, done.code)
        self.assertRegex(done.stderr, r"mongod on :\d+ did not become PRIMARY within 2s")
        self.assertNotIn("vars: ", done.stdout)
        self.assertEqual(0, self.left_over())

    def test_another_server_holding_the_port_is_not_taken_for_ours(self) -> None:
        done = self.source(STUB_OTHER_SERVER="/somebody/elses/data", IT_LOCAL_START_SECONDS="2")
        self.assertEqual(1, done.code)
        self.assertRegex(done.stderr, r"no mongod of this run's own answered on :\d+ within 2s \(another server holds the port\?\)")
        self.assertEqual(0, self.left_over())

    def test_no_mongosh_is_said(self) -> None:
        bare = self.path("bare")
        os.makedirs(bare)
        os.remove(os.path.join(self.fakes.bin, "mongosh"))
        for tool in ("python3", "bash", "dirname", "mktemp", "seq", "sleep", "rm", "cat", "ls", "grep", "env"):
            for directory in ("/usr/bin", "/bin"):
                if os.path.exists(os.path.join(directory, tool)):
                    os.symlink(os.path.join(directory, tool), os.path.join(bare, tool))
                    break
        done = self.source(path=bare)
        self.assertEqual(1, done.code)
        self.assertIn("no mongosh on PATH (brew install mongosh)", done.stderr)


if __name__ == "__main__":
    unittest.main()
