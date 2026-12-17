#!/usr/bin/env python3
"""The pure decisions split out of effectful tools (mixed-py rest, batch 3): the pre-commit hook's first failed
generated list, whether gh's stderr is passed on, gh's answer parsed, and what an in-memory release download writes.
Run: python3 scripts/mixed_py_rest_3_test.py"""
from __future__ import annotations

import importlib.machinery
import os
import sys
import types
import unittest
from typing import Any

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from vcs import tool_github  # noqa: E402


def loaded(path: str) -> Any:
    loader = importlib.machinery.SourceFileLoader("rest3_pre_commit", os.path.join(HERE, path))
    module = types.ModuleType(loader.name)
    module.__file__ = loader.path
    sys.modules[loader.name] = module  # a dataclass of the module looks itself up here
    loader.exec_module(module)
    return module


pre_commit = loaded("hooks/pre-commit")


class FirstFailureTest(unittest.TestCase):
    def test_every_list_brought_current_is_no_failure(self) -> None:
        self.assertEqual("", pre_commit.first_failure("/top", lambda *_: True))

    def test_the_first_list_that_cannot_be_regenerated_is_named_and_the_rest_not_tried(self) -> None:
        tried = []

        def regen(top: str, script: str, arguments: tuple, listed: str) -> bool:  # type: ignore[type-arg]
            tried.append(listed)
            return len(tried) < 2

        message = pre_commit.first_failure("/top", regen)
        self.assertEqual(2, len(tried))
        self.assertEqual(pre_commit.failure(pre_commit.GENERATED[1][0], pre_commit.GENERATED[1][1]), message)


class GhAnswerTest(unittest.TestCase):
    def test_stderr_is_passed_on_only_when_it_said_something_and_quiet_was_not_asked(self) -> None:
        self.assertTrue(tool_github.echoed("boom", False))
        self.assertFalse(tool_github.echoed("boom", True))
        self.assertFalse(tool_github.echoed("", False))

    def test_an_answer_is_json_only_when_gh_succeeded(self) -> None:
        self.assertEqual({"a": 1}, tool_github.parsed_json(0, '{"a": 1}'))
        self.assertIsNone(tool_github.parsed_json(1, '{"a": 1}'))
        self.assertIsNone(tool_github.parsed_json(0, "not json"))


class InMemoryReleaseTest(unittest.TestCase):
    def test_a_download_says_what_it_writes_and_writes_nothing_itself(self) -> None:
        gh = tool_github.InMemoryGh(releases={"v1": {"a.txt": b"hello"}})
        reply = gh.answer(["release", "download", "v1", "-p", "a.txt", "-O", "/nowhere/a.txt"])
        self.assertEqual((0, ("/nowhere/a.txt", b"hello")), (reply.code, reply.written))
        self.assertFalse(os.path.exists("/nowhere/a.txt"))

    def test_a_missing_asset_or_release_writes_nothing(self) -> None:
        gh = tool_github.InMemoryGh(releases={"v1": {}})
        self.assertIsNone(gh.answer(["release", "download", "v1", "-p", "x", "-O", "/n/x"]).written)
        self.assertEqual(1, gh.answer(["release", "view", "v2"]).code)


if __name__ == "__main__":
    unittest.main()
