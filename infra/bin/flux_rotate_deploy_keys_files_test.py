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


class SecretFromFiles(unittest.TestCase):
    def test_the_secret_carries_the_key_files_bytes_and_the_known_hosts(self) -> None:
        files = Files.in_memory()
        files.write_bytes("/w/read", b"private\n")
        files.write_bytes("/w/read.pub", b"ssh-ed25519 KEY comment\n")
        rotation = flux.Rotation({}, False, "/w", files, flux.Shell())
        rotation.known_hosts = "github.com ssh-ed25519 AAAA\n"
        data = json.loads(rotation.secret("read"))["data"]
        self.assertEqual(
            {"identity": b"private\n", "identity.pub": b"ssh-ed25519 KEY comment\n",
             "known_hosts": b"github.com ssh-ed25519 AAAA\n"},
            {name: base64.b64decode(value) for name, value in data.items()})


class MissingTool(unittest.TestCase):
    def test_a_tool_not_on_the_environments_path_ends_the_run(self) -> None:
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            code = flux.main(["--dry-run"], {"PATH": "/nonexistent-dir"}, Files.in_memory())
        self.assertEqual((1, "missing: gh\n"), (code, err.getvalue()))


if __name__ == "__main__":
    unittest.main()
