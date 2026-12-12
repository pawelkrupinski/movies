#!/usr/bin/env python3
"""The scripts/ci tools that read and write their files through ci_machine (the sparse checkout's one file seam): each
runs here over an in-memory ci_machine, so none reaches the disk itself."""
from __future__ import annotations

import os
import sys
import unittest
from contextlib import AbstractContextManager
from typing import Any, Dict, Optional
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import coupling_rows  # noqa: E402
import gating_checks  # noqa: E402
import js_quality_ratchet  # noqa: E402
import python_floor_lint  # noqa: E402


class InMemoryMachine:
    """ci_machine's file calls over a dict of path -> text."""

    def __init__(self, files: Dict[str, str]) -> None:
        self.files = files

    def read_text(self, path: str, encoding: Optional[str] = None, errors: Optional[str] = None) -> str:
        if path not in self.files:
            raise FileNotFoundError(path)
        return self.files[path]

    def write_text(self, path: str, text: str, encoding: Optional[str] = None) -> None:
        self.files[path] = text

    def exists(self, path: str) -> bool:
        return path in self.files

    def patched(self) -> AbstractContextManager[Any]:
        return mock.patch.multiple(ci_machine, read_text=self.read_text, write_text=self.write_text, exists=self.exists)


class ReadsThroughTheMachine(unittest.TestCase):
    def test_gating_registry_loads_and_saves_in_memory(self) -> None:
        machine = InMemoryMachine({"reg.tsv": "# note\n" + gating_checks.HEADER + "\njob\tmain.yml\tbuild\tunproven\t\n"})
        with machine.patched():
            rows = gating_checks.load("reg.tsv")
            rows[0]["proven"] = "7"
            gating_checks.save("reg.tsv", rows)
        self.assertEqual("# note\n" + gating_checks.HEADER + "\njob\tmain.yml\tbuild\t7\n", machine.files["reg.tsv"])

    def test_coupling_baseline_update_reads_and_writes_in_memory(self) -> None:
        machine = InMemoryMachine({"current.tsv": "cycle-edge\ta>b\t3\n"})
        with machine.patched(), mock.patch.object(coupling_rows, "_stage_text", return_value=None):
            sides, rows = coupling_rows.update("current.tsv", "baseline.tsv")
        self.assertEqual([], sides)
        self.assertEqual(coupling_rows.parse(machine.files["baseline.tsv"]), rows)

    def test_coupling_baseline_absent_is_none(self) -> None:
        with InMemoryMachine({}).patched():
            self.assertIsNone(coupling_rows._text_if_present("nothing.tsv"))  # pyright: ignore[reportPrivateUsage]

    def test_js_ratchet_areas_read_in_memory(self) -> None:
        machine = InMemoryMachine({"areas.tsv": "# area\tkind\tpaths\nweb\tjs\tweb/a web/b/\n"})
        with machine.patched():
            self.assertEqual(("web/a/", "web/b/"), js_quality_ratchet.production_paths("areas.tsv"))

    def test_python_floor_is_read_in_memory(self) -> None:
        machine = InMemoryMachine({os.path.join("root", python_floor_lint.RUNNER): 'x\nPythonFloor="3.9"\n'})
        with machine.patched():
            self.assertEqual((3, 9), python_floor_lint.floor_of("root"))


if __name__ == "__main__":
    unittest.main()
