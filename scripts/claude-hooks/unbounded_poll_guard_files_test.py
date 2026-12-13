#!/usr/bin/env python3
"""scripts/claude-hooks/unbounded-poll-guard: the scratch script a background command runs is read through Files, and the
variables of its path come from the environment it is handed (an in-memory disk, no real file)."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
from seams.tool_files import Files  # noqa: E402

LOOP = "while true; do sleep 1; done\n"


def load():
    loader = importlib.machinery.SourceFileLoader("unbounded_poll_guard", os.path.join(HERE, "unbounded-poll-guard"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


guard = load()


class ScratchScriptsOnInMemoryDisk(unittest.TestCase):
    def reader(self, files: Files, env=None):
        return guard.Reader("/work", files, env or {})

    def test_a_polling_scratch_script_is_read_through_files_and_refused(self) -> None:
        files = Files.in_memory()
        files.write_text("/private/tmp/s/poll.sh", LOOP)
        with self.assertRaises(guard.Finding):
            self.reader(files).check("bash /private/tmp/s/poll.sh")

    def test_crlf_lines_read_as_the_old_open_read_them(self) -> None:
        files = Files.in_memory()
        files.write_text("/private/tmp/s/poll.sh", LOOP.replace("\n", "\r\n"))
        self.assertEqual(LOOP, self.reader(files).script_text("/private/tmp/s/poll.sh", {}, {}))

    def test_a_script_outside_the_scratch_directories_or_over_the_size_bound_is_not_read(self) -> None:
        files = Files.in_memory()
        files.write_text("/home/u/poll.sh", LOOP)
        files.write_text("/private/tmp/s/big.sh", "#" * (guard.MAX_SCRIPT_BYTES + 1))
        self.assertIsNone(self.reader(files).script_text("/home/u/poll.sh", {}, {}))
        self.assertIsNone(self.reader(files).script_text("/private/tmp/s/big.sh", {}, {}))
        self.assertIsNone(self.reader(files).script_text("/private/tmp/s/missing.sh", {}, {}))

    def test_a_variable_in_the_path_is_the_handed_environments(self) -> None:
        files = Files.in_memory()
        files.write_text("/private/tmp/s/poll.sh", LOOP)
        self.assertEqual(LOOP, self.reader(files, {"SCRATCH": "/private/tmp/s"}).script_run_by(
            "/bin/bash", ["$SCRATCH/poll.sh"], {}, {}))
        with self.assertRaises(guard.Finding):
            self.reader(files, {"SCRATCH": "/private/tmp/s"}).check("bash $SCRATCH/poll.sh")


if __name__ == "__main__":
    unittest.main()
