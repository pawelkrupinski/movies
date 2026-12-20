#!/usr/bin/env python3
"""THE BlobSource CONTRACT (pure_move_blobs.py): `CatFileBlobs` against a temporary repository git itself makes, `InMemoryBlobs`
over a dict, the same assertions -- so the unit tests that run on the fake hold for git."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from typing import Callable

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
import pure_move_blobs  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

BINARY = b"\xff\xfe\x00 not utf-8\n"


class Contract:
    def source(self) -> pure_move_blobs.BlobSource:
        raise NotImplementedError

    def check_contents(self, assert_equal: Callable[[object, object], None]) -> None:
        source = self.source()
        assert_equal(source.get("HEAD", "a/one.txt"), b"one\n")
        assert_equal(source.get("HEAD", "two.bin"), BINARY)
        assert_equal(source.get("HEAD", "absent.txt"), None)
        assert_equal(source.get("nosuchrev", "a/one.txt"), None)
        assert_equal(source.get("HEAD", "a/one.txt"), b"one\n")  # the stream survives a miss


class InMemoryContract(unittest.TestCase, Contract):
    def source(self) -> pure_move_blobs.BlobSource:
        return pure_move_blobs.InMemoryBlobs({"HEAD:a/one.txt": b"one\n", "HEAD:two.bin": BINARY})

    def test_contents(self) -> None:
        self.check_contents(self.assertEqual)


class CatFileContract(unittest.TestCase, Contract):
    def source(self) -> pure_move_blobs.BlobSource:
        return pure_move_blobs.CatFileBlobs()

    def test_contents(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            git = tool_git.Git(tool_process.SubprocessRunner(), cli_harness.isolated_env(os.environ), root)
            git.text("init", "-q", "-b", "main")
            os.makedirs(os.path.join(root, "a"))
            for name, data in (("a/one.txt", b"one\n"), ("two.bin", BINARY)):
                with open(os.path.join(root, name), "wb") as f:
                    f.write(data)
            git.text("add", "-A")
            git.text("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "x")
            before = os.getcwd()
            os.chdir(root)
            try:
                self.check_contents(self.assertEqual)
            finally:
                os.chdir(before)


if __name__ == "__main__":
    unittest.main()
