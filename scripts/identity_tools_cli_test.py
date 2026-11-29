#!/usr/bin/env python3
"""scripts/identity-tools, black-box (cli_harness): the JVM sequences the shell spec (scripts/identity-tools-test.sh) does
not run -- the JVM every identity tool runs in, its slot, and where its output and working directory go -- on the command
and, byte for byte, on the frozen library (KINOWO_IDENTITY_TOOLS_LEGACY=1: the same command line, the same answer).
Run: python3 scripts/identity_tools_cli_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

JAVA = '''import os
with open(os.environ["STUB"] + "/java", "w") as f:
    f.write(os.getcwd() + "\\n" + " ".join(argv) + "\\n")
out("to stdout")
err("to stderr")
'''
OPTIONS = ("-Xmx6g", "-Duser.language=en", "-Duser.country=US", "-Djava.awt.headless=true",
           "--sun-misc-unsafe-memory-access=allow")


class IdentityToolsCliTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts", "identity-tools")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("java", JAVA)
        self.tree = self.path("tree")
        os.makedirs(self.tree)

    def environment(self, legacy: bool) -> Dict[str, Optional[str]]:
        return {"KINOWO_JVM_SLOTS": "1", "KINOWO_IDENTITY_CACHE": self.path("cache"), "KINOWO_JVM_SLOT_POLL": "0.05",
                "KINOWO_JVM_SLOT_HELD": None, "STUB": self.work, "IDENTITY_TOOL": "demo",
                "KINOWO_IDENTITY_TOOLS_LEGACY": "1" if legacy else None}

    def both(self, *args: str) -> "list[cli_harness.Done]":
        return [self.run_tool(*args, env=self.environment(legacy)) for legacy in (False, True)]

    def test_the_jvm_every_identity_tool_runs_in_is_one_word_a_line_as_the_library_has_it(self) -> None:
        current, legacy = self.both("java-words")
        self.assertEqual(0, current.code, current.output)
        self.assertEqual(["java", *OPTIONS], current.stdout.splitlines()[:6])
        self.assertEqual((legacy.code, legacy.stdout), (current.code, current.stdout))

    def test_a_log_line_names_the_tool(self) -> None:
        for done in self.both("log", "two", "words"):
            self.assertEqual("[demo] two words\n", done.stderr)

    def test_java_under_a_slot_runs_in_the_tree_its_output_in_the_files_named(self) -> None:
        for legacy in (False, True):
            out, err = self.path(f"out{legacy}"), self.path(f"err{legacy}")
            done = self.run_tool("java-slotted-to", "demo", self.tree, out, err, "-cp", "x", "Main", env=self.environment(legacy))
            self.assertEqual(0, done.code, done.output)
            cwd, command = self.read("java").splitlines()[:2]
            self.assertEqual((os.path.realpath(self.tree), True), (os.path.realpath(cwd), command.endswith("-cp x Main")))
            self.assertEqual(("to stdout\n", "to stderr\n"), (self.read(f"out{legacy}"), self.read(f"err{legacy}")))

    def test_both_streams_into_one_log_when_one_is_named(self) -> None:
        for legacy in (False, True):
            log = self.path(f"log{legacy}")
            done = self.run_tool("identity_java_slotted", "demo", self.tree, log, "Main", env=self.environment(legacy))
            self.assertEqual(0, done.code, done.output)
            self.assertEqual({"to stdout", "to stderr"}, set(self.read(f"log{legacy}").splitlines()))

    def test_an_unknown_command_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.run_tool("frobnicate", env=self.environment(False)).code)


if __name__ == "__main__":
    unittest.main()
