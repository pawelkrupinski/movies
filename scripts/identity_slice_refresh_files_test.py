#!/usr/bin/env python3
"""scripts/identity_slice_refresh over in-memory files and a scripted runner: a case's slice files are replaced by the
ones identity-slice pinned (a stale one it did not pin is removed), its expected.tsv is kept, and the log the re-emit
wrote is read back through the Files seam -- no disk of the test's own."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
from seams.tool_files import Files  # noqa: E402
import identity_slice_refresh  # noqa: E402
import tool_process  # noqa: E402

CASE = "/work/slices/uk-fallen-angels-1111"
EXPECTED = "venue\trawTitle\tfilm\tlabel\nRegent\tFallen Angels\ttmdb:9\tjudged\n"


class PinningRunner:
    """identity-slice as the tool sees it: pins one slice under its emit root and says where in the log it is handed."""

    def __init__(self, files: Files, exit_code: int = 0) -> None:
        self.files, self.exit_code = files, exit_code
        self.commands: List[tool_process.Command] = []

    def run(self, command: tool_process.Command) -> int:
        self.commands.append(command)
        pinned = os.path.join(command.env["KINOWO_IDENTITY_SLICE_EMIT_ROOT"], "uk-new-0000")
        self.files.write_text(os.path.join(pinned, "slice.json.gz"), "fresh\n")
        assert command.log is not None
        self.files.write_text(command.log, f"--emit-case: 1 listing(s) pinned in {pinned} (IdentitySliceCasesSpec replays it):\r\n")
        return self.exit_code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        raise AssertionError(command)


class RefreshFilesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory("/work")
        self.files.write_text(f"{CASE}/expected.tsv", EXPECTED)
        self.files.write_text(f"{CASE}/slice.json.gz", "stale\n")
        self.files.write_text(f"{CASE}/rows.json.gz", "stale\n")

    def refresh(self, runner: PinningRunner) -> identity_slice_refresh.Refresh:
        return identity_slice_refresh.Refresh({"IDENTITY_SLICE": "identity-slice"}, runner, self.files, [], "/scratch/refresh")

    def test_the_pinned_slice_files_replace_the_cases_and_its_expected_tsv_stays(self) -> None:
        runner = PinningRunner(self.files)
        self.assertTrue(self.refresh(runner).case(CASE))
        self.assertEqual("fresh\n", self.files.read_text(f"{CASE}/slice.json.gz"))
        self.assertFalse(self.files.exists(f"{CASE}/rows.json.gz"))  # identity-slice pinned none: the stale one goes
        self.assertEqual(EXPECTED, self.files.read_text(f"{CASE}/expected.tsv"))
        self.assertEqual(["--key", "Regent|Fallen Angels"], [*runner.commands[0].argv[2:4]])  # the listing it names

    def test_a_failed_reemit_leaves_the_case_as_it_was(self) -> None:
        self.assertFalse(self.refresh(PinningRunner(self.files, exit_code=3)).case(CASE))
        self.assertEqual("stale\n", self.files.read_text(f"{CASE}/slice.json.gz"))
        self.assertTrue(self.files.exists(f"{CASE}/rows.json.gz"))

    def test_a_directory_without_expected_tsv_is_no_case(self) -> None:
        self.files.remove(f"{CASE}/expected.tsv")
        self.assertFalse(self.refresh(PinningRunner(self.files)).case(CASE))

    def test_each_listing_key_is_asked_for_with_its_own_key_flag_in_order(self) -> None:
        self.assertEqual(["--key", "A|a", "--key", "B|b"], identity_slice_refresh.key_arguments(["A|a", "B|b"]))
        self.assertEqual([], identity_slice_refresh.key_arguments([]))

    def test_a_step_not_done_leaves_the_case_as_it_was_for_its_reason(self) -> None:
        identity_slice_refresh.left_unless(True, "unused")
        with self.assertRaisesRegex(identity_slice_refresh.LeftAsItWas, "no reason"):
            identity_slice_refresh.left_unless(False, "no reason")


if __name__ == "__main__":
    unittest.main()
