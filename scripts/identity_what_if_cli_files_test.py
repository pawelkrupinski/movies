#!/usr/bin/env python3
"""The kept sides' lock, the answers bound and the mirror's fences of identity-what-if, over in-memory files (the
black-box suites, identity_what_if_cli_test.py and _mirror_test.py, run the real tool over real directories)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, cast

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from identity_what_if_cli_context import Context  # noqa: E402
from identity_what_if_cli_mirror import Mirror  # noqa: E402
from identity_what_if_cli_options import Options  # noqa: E402
from identity_what_if_cli_resolve import Resolver  # noqa: E402
from identity_what_if_cli_sides import SideKey, Sides, failed_asks  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

DEAD = "999999999"  # past any pid: no such process
FENCES = "/mirror/kinowo"


class NoRunner:
    def run(self, command: tool_process.Command) -> int:
        raise AssertionError(command)

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        raise AssertionError(command)


def context(files: Files, slept: List[float]) -> Context:
    env = {"HOME": "/home", "KINOWO_MIRROR_FENCE_DIR": "/mirror"}
    return Context(Options(argv=[]), env, NoRunner(), lambda: 1000.0, slept.append, files)


class SidesFilesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.ctx = context(self.files, [])
        self.sides = Sides(self.ctx, cast(Resolver, None), SideKey("hash", "live"), [])
        self.directory = os.path.join(self.sides.root("pl", "abc"), "2026-12-10T12:00:00Z")

    def test_the_lock_is_a_directory_claimed_with_this_runs_pid(self) -> None:
        self.sides.lock(self.directory)
        self.assertEqual(f"{self.ctx.pid}\n", self.files.read_text(self.directory + ".lock/pid"))

    def test_a_lock_left_by_a_dead_run_is_broken_and_taken(self) -> None:
        self.files.write_text(self.directory + ".lock/pid", DEAD + "\n")
        self.sides.lock(self.directory)
        self.assertEqual(f"{self.ctx.pid}\n", self.files.read_text(self.directory + ".lock/pid"))

    def test_a_side_is_complete_when_its_directory_holds_prod_and_final(self) -> None:
        self.assertFalse(self.sides.complete(self.directory))
        self.files.write_text(self.directory + "/prod.tsv", "x")
        self.assertFalse(self.sides.complete(self.directory))
        self.files.write_text(self.directory + "/final.tsv", "x")
        self.assertTrue(self.sides.complete(self.directory))

    def test_a_side_whose_live_asks_failed_past_the_bound_is_not_ok(self) -> None:
        self.files.write_text(self.directory + "/answers.txt", "40 live request(s) (x; 26 failed) y\n")
        self.assertFalse(self.sides.answers_ok(self.directory, "base"))
        self.files.write_text(self.directory + "/answers.txt", "40 live request(s) (x; 2 failed) y\n")
        self.assertTrue(self.sides.answers_ok(self.directory, "base"))

    def test_a_refused_sides_error_names_the_urls_whose_final_ask_failed(self) -> None:
        log = ("[what-if] failed a.example https://a.example/x.jpg HttpStatusException: HTTP 404\n"
               "[what-if] failed a.example https://a.example/x.jpg HttpStatusException: HTTP 404\n"
               "[what-if] a.example answered 429: at most 2 request(s)\n")
        self.assertEqual("\n  failed: a.example https://a.example/x.jpg", failed_asks(log))
        self.assertEqual("", failed_asks("nothing failed\n"))


class MirrorFilesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.ctx = context(self.files, [])
        self.mirror = Mirror(self.ctx)
        self.mine = f"{FENCES}/what-if-{self.ctx.pid}"

    def test_a_fence_is_put_whole_and_lingers_when_the_sides_are_read(self) -> None:
        self.mirror.put(self.mine, 5000, "run")
        self.mirror.fences.append(self.mine)
        self.assertRegex(self.files.read_text(self.mine), r"^\d+ run\n$")
        self.mirror.linger()
        self.assertRegex(self.files.read_text(self.mine), r"^\d+ linger\n$")

    def test_the_fence_lingers_from_the_contexts_clock_not_the_machines(self) -> None:
        self.mirror.put(self.mine, 5000, "run")
        self.mirror.fences.append(self.mine)
        self.mirror.linger()
        self.assertEqual(f"{1000 + self.mirror.linger_minutes * 60} linger\n", self.files.read_text(self.mine))

    def test_a_dead_runs_fence_is_removed_and_no_other_run_is_waited_for(self) -> None:
        self.files.write_text(f"{FENCES}/what-if-{DEAD}", "99999999999 run\n")
        self.assertEqual([], self.mirror.other_runs(FENCES))
        self.assertFalse(self.files.exists(f"{FENCES}/what-if-{DEAD}"))


if __name__ == "__main__":
    unittest.main()
