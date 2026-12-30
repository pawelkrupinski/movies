#!/usr/bin/env python3
"""scripts/mongo-fcv: the black-box cases (read-only, bad arguments, one vault run and one tunnel) drive the tool with
`secrets`, `ssh` and `mongosh` as fakes on PATH; the decision cases (every refusal, the raise, the idempotent second
run, a resumed change) call the tool in process with an injected clock and a scripted Runner, so no date or Mongo is
touched. Never run against prod."""
from __future__ import annotations

import contextlib
import datetime
import io
import json
import os
import sys
import unittest
from typing import List, NoReturn, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
import tool_process  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mongo_fcv  # noqa: E402

TOOL = cli_harness.tool_path("scripts/mongo_fcv.py", "scripts/mongo-fcv")
SECRETS = '''
shift 2
while [ "$1" != "--" ]; do v="FAKE_$1"; export "$1=${!v}"; shift; done
shift
exec "$@"
'''
SSH = '''
import signal, socket
listener = socket.socket()
listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
listener.bind(("127.0.0.1", int(argv[argv.index("-L") + 1].split(":")[0])))
listener.listen(5)
signal.pause()
'''
MONGOSH = '''
text = " ".join(argv)
if "ping" in text:
    exit(0)
with open(env["CALLS"], "a") as f:
    f.write("setFeatureCompatibilityVersion" if "setFeatureCompatibilityVersion" in text else "read")
    f.write("\\n")
if "buildInfo" in text:
    out('{"version":"9.0.9","fcv":{"version":"8.3"}}')
else:
    err("fake mongosh: unexpected " + text); exit(3)
'''
BEFORE = datetime.date(2027, 1, 5)
ON = datetime.date(2027, 1, 6)


def reading(server: str = "9.0.9", version: str = "8.3", target: Optional[str] = None,
            previous: Optional[str] = None) -> str:
    fcv = {k: v for k, v in (("version", version), ("targetVersion", target), ("previousVersion", previous)) if v}
    return json.dumps({"version": server, "fcv": fcv})


class ScriptedRunner:
    """Answers each mongosh run in turn: the reads from `reads`, setFCV with `set_answer`; records every script run."""

    def __init__(self, reads: Sequence[str]) -> None:
        self.reads, self.scripts = list(reads), []  # type: List[str], List[str]

    def run(self, command: tool_process.Command) -> int:
        raise AssertionError("only capture is used")

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        js = command.argv[command.argv.index("--eval") + 1]
        self.scripts.append(js)
        if "setFeatureCompatibilityVersion" in js:
            return tool_process.Captured(0, 'warning\n{"ok":1}\n', "")
        return tool_process.Captured(0, "warning\n" + self.reads.pop(0) + "\n", "")

    def raised(self) -> bool:
        return any("setFeatureCompatibilityVersion" in js for js in self.scripts)


def run_in_process(runner: ScriptedRunner, raising: bool, today: datetime.date) -> "tuple[int, str, str]":
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        code = mongo_fcv.FcvTool({"MONGO_ROOT_URI": "mongodb://root@h/admin"}, runner).run(raising, today)
    return code, out.getvalue(), err.getvalue()


class MongoFcvBlackBox(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.calls_file = self.path("mongosh-calls")
        self.fakes.script("secrets", SECRETS, shell="/bin/bash")
        self.fakes.program("ssh", SSH)
        self.fakes.program("mongosh", MONGOSH)

    def fcv(self, *args: str) -> cli_harness.Done:
        return self.run_tool(*args, env={
            "CALLS": self.calls_file, "MONGODB_URI": None, "MONGO_ROOT_URI": None, "MONGO_CI_READ_URI": None,
            "KINOWO_MONGO_SSH": None, "PROD_OPS_TUNNELLED": None, "PROD_TUNNEL_PORT": None,
            "FAKE_MONGODB_URI": "mongodb://kinowo_app_2:pw@10.20.0.13:27017/kinowo?authSource=kinowo",
            "FAKE_MONGO_ROOT_URI": "mongodb://kinowo_root:rootpw@10.20.0.13:27017/admin?authSource=admin"})

    def mongosh_log(self) -> List[str]:
        return self.read("mongosh-calls").splitlines() if os.path.exists(self.calls_file) else []

    def test_read_only_prints_version_and_fcv_and_changes_nothing_over_one_vault_run_and_one_tunnel(self) -> None:
        done = self.fcv()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("server 9.0.9, featureCompatibilityVersion 8.3", done.stdout)
        self.assertEqual(["read"], self.mongosh_log())
        self.assertEqual([["run", "movies", "MONGODB_URI", "MONGO_ROOT_URI"]], [c[:4] for c in self.fakes.calls("secrets")])
        self.assertEqual(1, len(self.fakes.calls("ssh")))

    def test_any_argument_but_exactly_raise_9_0_exits_2_before_the_vault_or_mongo_is_asked(self) -> None:
        for bad in (["--raise"], ["--raise", "9.1"], ["--raise", "8.3"], ["--raise", "9.0", "x"], ["9.0"], ["--apply"]):
            with self.subTest(bad=bad):
                self.fakes.clear()
                done = self.fcv(*bad)
                self.assertEqual(2, done.code, done.output)
                self.assertEqual([], self.fakes.calls())
                self.assertEqual([], self.mongosh_log())

    def test_help_prints_the_header_and_exits_0(self) -> None:
        done = self.fcv("--help")
        self.assertEqual(0, done.code, done.output)
        self.assertIn("--raise 9.0", done.stdout)
        self.assertEqual([], self.fakes.calls())


class MongoFcvDecisions(unittest.TestCase):
    def test_read_only_before_the_burn_in_says_when_and_never_sets(self) -> None:
        runner = ScriptedRunner([reading()])
        code, out, _ = run_in_process(runner, False, BEFORE)
        self.assertEqual(0, code)
        self.assertIn("next step: not yet, the burn-in lasts until 2027-01-06", out)
        self.assertFalse(runner.raised())

    def test_read_only_after_the_burn_in_names_the_raise_command(self) -> None:
        runner = ScriptedRunner([reading()])
        code, out, _ = run_in_process(runner, False, ON)
        self.assertEqual(0, code)
        self.assertIn("scripts/mongo-fcv --raise 9.0", out)
        self.assertFalse(runner.raised())

    def test_read_only_shows_a_change_in_progress(self) -> None:
        _, out, _ = run_in_process(ScriptedRunner([reading(target="9.0", previous="8.3")]), False, ON)
        self.assertIn("targetVersion 9.0, previousVersion 8.3", out)

    def test_raise_on_the_burn_in_date_sets_with_confirm_and_reads_back(self) -> None:
        runner = ScriptedRunner([reading(), reading(version="9.0")])
        code, out, _ = run_in_process(runner, True, ON)
        self.assertEqual(0, code)
        self.assertTrue(runner.raised())
        self.assertIn('setFeatureCompatibilityVersion: "9.0", confirm: true', runner.scripts[1])
        self.assertIn("== after: server 9.0.9, featureCompatibilityVersion 9.0", out)

    def test_raise_the_day_before_is_refused_and_sets_nothing(self) -> None:
        runner = ScriptedRunner([reading()])
        code, _, err = run_in_process(runner, True, BEFORE)
        self.assertEqual(1, code)
        self.assertIn("burn-in lasts until 2027-01-06", err)
        self.assertFalse(runner.raised())

    def test_raise_refused_when_the_server_is_not_9_0(self) -> None:
        for server in ("8.3.2", "9.1.0", "9.0"):
            with self.subTest(server=server):
                runner = ScriptedRunner([reading(server=server)])
                code, _, err = run_in_process(runner, True, ON)
                self.assertEqual(1, code)
                self.assertIn("does not start with 9.0.", err)
                self.assertFalse(runner.raised())

    def test_raise_refused_when_the_fcv_is_not_8_3_or_a_change_is_in_progress(self) -> None:
        for case in (reading(version="8.2"), reading(version="8.3", target="8.2", previous="8.3"),
                     reading(version="9.0", target="8.3", previous="9.0")):
            with self.subTest(case=case):
                runner = ScriptedRunner([case])
                code, _, err = run_in_process(runner, True, ON)
                self.assertEqual(1, code)
                self.assertIn("must be exactly 8.3", err)
                self.assertFalse(runner.raised())

    def test_a_half_done_change_to_9_0_is_resumed(self) -> None:
        runner = ScriptedRunner([reading(target="9.0", previous="8.3"), reading(version="9.0")])
        code, out, _ = run_in_process(runner, True, ON)
        self.assertEqual(0, code)
        self.assertTrue(runner.raised())
        self.assertIn("(resuming)", out)

    def test_a_second_run_reports_already_9_0_and_changes_nothing_even_before_the_date(self) -> None:
        runner = ScriptedRunner([reading(version="9.0")])
        code, out, _ = run_in_process(runner, True, BEFORE)
        self.assertEqual(0, code)
        self.assertIn("already 9.0", out)
        self.assertFalse(runner.raised())

    def test_mongosh_failure_ends_the_tool_with_its_status(self) -> None:
        class Failing(ScriptedRunner):
            def capture(self, command: tool_process.Command) -> tool_process.Captured:
                return tool_process.Captured(7, "", "boom")

        with self.assertRaises(SystemExit) as caught:
            run_in_process(Failing([]), True, ON)
        self.assertEqual(7, caught.exception.code)

    def test_without_the_tunnel_it_becomes_with_prod_mongo_running_itself_again(self) -> None:
        class Replaced(Exception):
            pass

        replaced: List[List[str]] = []

        def replace(argv: Sequence[str]) -> NoReturn:
            replaced.append(list(argv))
            raise Replaced()

        with self.assertRaises(Replaced):
            mongo_fcv.main(["--raise", "9.0"], {}, replace, lambda: 0.0)
        self.assertEqual([[mongo_fcv.WITH_PROD_MONGO, "--both", "env", "PROD_OPS_TUNNELLED=1", sys.executable,
                           os.path.abspath(mongo_fcv.__file__), "--raise", "9.0"]], replaced)


if __name__ == "__main__":
    unittest.main()
