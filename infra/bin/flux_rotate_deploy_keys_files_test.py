#!/usr/bin/env python3
"""infra/bin/flux_rotate_deploy_keys.py's file reads over the in-memory Files: the Secret carries the key files'
bytes base64-encoded, and a missing tool ends the run before any scratch directory is made.

    python3 infra/bin/flux_rotate_deploy_keys_files_test.py
"""
from __future__ import annotations

import base64
import contextlib
import io
import json
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import flux_rotate_deploy_keys as flux  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402


class SecretFromFiles(unittest.TestCase):
    def test_the_secret_carries_the_key_files_bytes_and_the_known_hosts(self) -> None:
        files = Files.in_memory()
        files.write_bytes("/w/read", b"private\n")
        files.write_bytes("/w/read.pub", b"ssh-ed25519 KEY comment\n")
        rotation = flux.Rotation({}, False, "/w", files, flux.Shell(RecordingRunner(), {}), 0.0)
        rotation.known_hosts = "github.com ssh-ed25519 AAAA\n"
        data = json.loads(rotation.secret("read"))["data"]
        self.assertEqual(
            {"identity": b"private\n", "identity.pub": b"ssh-ed25519 KEY comment\n",
             "known_hosts": b"github.com ssh-ed25519 AAAA\n"},
            {name: base64.b64decode(value) for name, value in data.items()})


class ClockOnce(unittest.TestCase):
    def test_the_stamp_is_the_one_reading_formatted_in_utc(self) -> None:
        self.assertEqual(("19700101T000000Z", "2001-09-09T01:46:40Z"),
                         (flux.utc("%Y%m%dT%H%M%SZ", 0.0), flux.utc("%Y-%m-%dT%H:%M:%SZ", 1_000_000_000.0)))


class ShellOverTheRunner(unittest.TestCase):
    def test_stdin_is_the_text_given_or_closed_and_stderr_is_this_processs(self) -> None:
        runner = RecordingRunner()
        shell = flux.Shell(runner, {"A": "1"})
        shell.run(["ssh-keygen", "-lf", "-"], "line\n")
        shell.run(["gh", "api"], None)
        self.assertEqual([("line\n", False, True), (None, True, True)],
                         [(c.input, c.closed_stdin, c.stderr_through) for c in runner.commands])

    def test_succeeds_is_the_status_being_zero(self) -> None:
        class Failing(RecordingRunner):
            def captured(self, command: Command) -> Captured:
                return Captured(1, "", "")
        self.assertEqual((True, False), (flux.Shell(RecordingRunner(), {}).succeeds(["gh"]),
                                         flux.Shell(Failing(), {}).succeeds(["gh"])))


class MissingTool(unittest.TestCase):
    def test_a_tool_not_on_the_environments_path_ends_the_run(self) -> None:
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            code = flux.main(["--dry-run"], {"PATH": "/nonexistent-dir"}, Files.in_memory(), RecordingRunner(), 0.0)
        self.assertEqual((1, "missing: gh\n"), (code, err.getvalue()))


if __name__ == "__main__":
    unittest.main()
