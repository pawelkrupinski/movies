#!/usr/bin/env python3
"""scripts/own-mongod.sh, black-box (cli_harness): the functions a caller SOURCES -- own_mongod_start <tag> (a single-node
replica set on a free port, its data in a temporary directory, the variables the caller reads) and own_mongod_stop (the
server ended and its data removed, safe twice and before a start) -- driven from a bash that sources it, against a fake
mongod (a process that stays up) and a fake mongosh (answering the data directory, the initiation and the state). No real
MongoDB. The same cases hold the shell library and its Python rewrite. Run: python3 scripts/own_mongod_test.py"""
from __future__ import annotations

import os
import signal
import sys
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
. "$TOOL"
own_mongod_start t; echo "start: $?"
echo "vars: ${OWN_MONGOD_URI-} ${OWN_MONGOD_PORT-} ${OWN_MONGOD_DATA-}"
[ -z "${OWN_MONGOD_DATA-}" ] || echo "data: $([ -d "$OWN_MONGOD_DATA" ] && echo present || echo absent)"
own_mongod_stop; echo "stop: $?"
echo "after: data=${OWN_MONGOD_DATA-} $(ls "$TMPDIR" | grep -c 'kinowo-t-mongo')"
own_mongod_stop; echo "again: $?"
"""


class OwnMongodTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts/own-mongod.sh")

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
        return self.run_tool("-c", script, tool="/bin/bash",
                             env={"TOOL": self.TOOL, "STUB_STATE": self.state, "IT_LOCAL_START_SECONDS": "3",
                                  **({"PATH": path} if path else {}), **env})

    def lines(self, done: cli_harness.Done) -> List[str]:
        return done.stdout.splitlines()

    def test_start_gives_the_caller_its_own_replica_set_and_stop_removes_it(self) -> None:
        done = self.source()
        self.assertEqual(0, done.code, done.output)
        lines = self.lines(done)
        port = [w for w in lines if w.startswith("vars: ")][0].split()[2]
        data = [w for w in lines if w.startswith("vars: ")][0].split()[3]
        self.assertIn(f"vars: mongodb://127.0.0.1:{port}/?directConnection=true {port} {data}", lines)
        self.assertIn(f"==> mongod v7.0.14 of this run's own on :{port} ({data})", lines)
        self.assertIn("start: 0", lines)
        self.assertIn("data: present", lines)
        self.assertEqual(["stop: 0", "again: 0"], [x for x in lines if x.startswith(("stop", "again"))])
        self.assertIn("after: data= 0", lines)
        self.assertFalse(os.path.exists(data))
        argv = self.fakes.calls("mongod")[0]
        self.assertEqual(["--replSet", "rs0", "--bind_ip", "127.0.0.1", "--port", port, "--dbpath", data,
                          "--wiredTigerCacheSizeGB", "1", "--logpath", f"{data}/mongod.log"], argv)
        with open(os.path.join(self.state, "initiate")) as handle:
            initiate = handle.read()
        self.assertEqual(f"rs.initiate({{_id: 'rs0', writeConcernMajorityJournalDefault: false, members: [{{_id: 0, host: '127.0.0.1:{port}'}}]}})", initiate)
        with open(os.path.join(self.state, "pids")) as handle:
            self.assertFalse(cli_harness.alive(int(handle.read().split()[0])))

    def test_stop_before_a_start_is_safe(self) -> None:
        done = self.source('. "$TOOL"; own_mongod_stop; echo "stop: $?"')
        self.assertEqual((0, "stop: 0\n"), (done.code, done.stdout))

    def test_a_mongod_that_exits_on_start_is_reported_with_its_log_and_stop_still_cleans_up(self) -> None:
        done = self.source(STUB_MONGOD_EXIT="1")
        self.assertIn("start: 1", self.lines(done))
        self.assertIn("mongod exited on start — see ", done.stderr)
        self.assertIn("after: data= 0", self.lines(done))

    def test_a_server_that_never_becomes_primary_fails_naming_the_log(self) -> None:
        done = self.source(STUB_NEVER_PRIMARY="1", IT_LOCAL_START_SECONDS="2")
        self.assertIn("start: 1", self.lines(done))
        self.assertRegex(done.stderr, r"mongod on :\d+ did not become PRIMARY within 2s")
        self.assertIn("after: data= 0", self.lines(done))

    def test_another_server_holding_the_port_is_not_taken_for_ours(self) -> None:
        done = self.source(STUB_OTHER_SERVER="/somebody/elses/data", IT_LOCAL_START_SECONDS="2")
        self.assertIn("start: 1", self.lines(done))
        self.assertRegex(done.stderr, r"no mongod of this run's own answered on :\d+ within 2s \(another server holds the port\?\)")
        self.assertIn("after: data= 0", self.lines(done))

    def test_no_mongosh_is_said(self) -> None:
        bare = self.path("bare")
        os.makedirs(bare)
        os.remove(os.path.join(self.fakes.bin, "mongosh"))
        for tool in ("python3", "bash", "dirname", "mktemp", "seq", "sleep", "rm", "cat", "ls", "grep"):
            for directory in ("/usr/bin", "/bin"):
                if os.path.exists(os.path.join(directory, tool)):
                    os.symlink(os.path.join(directory, tool), os.path.join(bare, tool))
                    break
        done = self.source(path=bare)
        self.assertIn("start: 1", self.lines(done))
        self.assertIn("no mongosh on PATH (brew install mongosh)", done.stderr)


if __name__ == "__main__":
    unittest.main()
