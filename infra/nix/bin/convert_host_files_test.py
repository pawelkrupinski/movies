#!/usr/bin/env python3
"""convert_host.refresh_host_key's known_hosts append over the in-memory Files (the black-box cases are
convert_host_test.py's): the scanned key lands after the file's own lines, and `ssh-keygen -R` runs first.

    python3 infra/nix/bin/convert_host_files_test.py
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(HERE))), "scripts", "lib"))
import convert_host  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class RefreshHostKey(unittest.TestCase):
    def refresh(self, files: Files, scanned: str) -> "list[list[str]]":
        calls: "list[list[str]]" = []

        def run(argv: "list[str]", **_kwargs: object) -> "subprocess.CompletedProcess[str]":
            calls.append(argv)
            return subprocess.CompletedProcess(argv, 0, stdout=scanned)

        with mock.patch.object(convert_host.subprocess, "run", run), mock.patch.dict(os.environ, {"HOME": "/home/u"}):
            convert_host.refresh_host_key("1.2.3.4", files)
        return calls

    def test_the_fresh_key_is_appended_after_what_known_hosts_holds(self) -> None:
        files = Files.in_memory()
        files.write_text("/home/u/.ssh/known_hosts", "other ssh-ed25519 AAAA\n")
        calls = self.refresh(files, "1.2.3.4 ssh-ed25519 AAAAfresh\n")
        self.assertEqual(["ssh-keygen", "-R", "1.2.3.4"], calls[0])
        self.assertEqual("other ssh-ed25519 AAAA\n1.2.3.4 ssh-ed25519 AAAAfresh\n",
                         files.read_text("/home/u/.ssh/known_hosts"))

    def test_an_empty_keyscan_writes_nothing(self) -> None:
        files = Files.in_memory()
        self.refresh(files, "")
        self.assertFalse(files.exists("/home/u/.ssh/known_hosts"))


if __name__ == "__main__":
    unittest.main()
