#!/usr/bin/env python3
"""registry-prune.py's decisions, as plain functions, and what the shell script did not do: a registry that cannot be
asked ends the run with exit 1 (the bash script exited 0 on an unreachable catalog and went on to the garbage collector).
The black-box cases against a fake registry are registry_prune_test.py's.
Run: python3 infra/nix/files/registry_prune_decisions_test.py"""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import subprocess
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.realpath(__file__))
TOOL = os.path.join(HERE, "registry-prune.py")


def load() -> ModuleType:
    spec = importlib.util.spec_from_loader("registry_prune", importlib.machinery.SourceFileLoader("registry_prune", TOOL))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["registry_prune"] = module  # a dataclass looks its module up by name
    spec.loader.exec_module(module)
    return module


prune = load()
MAIN = ["main-20261105040000-1111111", "main-20261106040000-2222222", "main-20261107030000-3333333"]


class DecisionsTest(unittest.TestCase):
    def test_the_newest_main_tags_are_the_latest_timestamps_and_no_other_tag(self) -> None:
        tags = [MAIN[0], "latest", MAIN[2], "main-2026-x", MAIN[1], "a" * 40]
        self.assertEqual([MAIN[2], MAIN[1]], prune.newest_main_tags(tags, 2))
        self.assertEqual([], prune.newest_main_tags(tags, 0))

    def test_a_handoff_is_a_commit_sha_tag_pushed_within_the_window(self) -> None:
        sha = "0" * 40
        self.assertTrue(prune.is_handoff(sha, 10.0, 1440))
        self.assertFalse(prune.is_handoff(sha, 1440.0, 1440), "the window's edge is out")
        self.assertFalse(prune.is_handoff(sha, None, 1440), "no tag link: not pushed here")
        self.assertFalse(prune.is_handoff("latest", 1.0, 1440))
        self.assertFalse(prune.is_handoff("0" * 39, 1.0, 1440))

    def test_the_keepers_are_the_newest_then_latest_when_there_is_one_then_the_handoffs(self) -> None:
        self.assertEqual([MAIN[2], "latest", "h"], prune.keeper_tags([MAIN[2], "latest", "h"], [MAIN[2]], ["h"]))
        self.assertEqual([MAIN[2]], prune.keeper_tags([MAIN[2]], [MAIN[2]], []))

    def test_a_digest_goes_once_and_only_when_no_keeper_holds_it(self) -> None:
        by_tag = {"a": "sha256:1", "b": "sha256:1", "c": "sha256:2", "d": None, "e": "sha256:3"}
        self.assertEqual(["sha256:1", "sha256:3"], prune.digests_to_delete(by_tag, ["sha256:2"]))


class UnreachableRegistryTest(unittest.TestCase):
    def test_a_registry_that_cannot_be_asked_fails_the_run_with_no_output(self) -> None:
        done = subprocess.run([sys.executable, "-I", "-B", TOOL, "http://127.0.0.1:9/v2", "2", "/nonexistent", "1440"],
                              capture_output=True, text=True)
        self.assertEqual((1, ""), (done.returncode, done.stdout))
        self.assertTrue(done.stderr.startswith("registry-prune: GET http://127.0.0.1:9/v2/_catalog?n=1000: "), done.stderr)

    def test_wrong_arguments_are_a_usage_error(self) -> None:
        done = subprocess.run([sys.executable, "-I", "-B", TOOL, "http://x/v2", "two", "/s", "1"], capture_output=True, text=True)
        self.assertEqual((2, ""), (done.returncode, done.stdout))
        self.assertIn("usage: registry-prune", done.stderr)


if __name__ == "__main__":
    unittest.main()
