#!/usr/bin/env python3
"""The scripts/ci tools that read and write their files through ci_machine (the sparse checkout's one file seam): each
runs here over an in-memory ci_machine, so none reaches the disk itself."""
from __future__ import annotations

import fnmatch
import os
import sys
import unittest
from contextlib import AbstractContextManager
from types import SimpleNamespace
from typing import Any, Dict, Iterator, List, Optional
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import coupling_rows  # noqa: E402
import gating_checks  # noqa: E402
import js_quality_ratchet  # noqa: E402
import ci_http_calls  # noqa: E402
import corpus_shape_diff  # noqa: E402
import drift_explorer  # noqa: E402
import header_tsv  # noqa: E402
import identity_live_drift  # noqa: E402
import mirror_pinned_images  # noqa: E402
import pull_pinned_image  # noqa: E402
import python_floor_lint  # noqa: E402
import reusable_workflow_inputs  # noqa: E402
import trend_github  # noqa: E402
import workflow_ceilings  # noqa: E402
import workflow_steps  # noqa: E402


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

    def is_file(self, path: str) -> bool:
        return path in self.files

    def read_bytes(self, path: str) -> bytes:
        return self.read_text(path).encode("utf-8")

    def lines(self, path: str, encoding: Optional[str] = None) -> Iterator[str]:
        return iter(self.read_text(path).splitlines(keepends=True))

    def append_text(self, path: str, text: str, encoding: Optional[str] = None) -> None:
        self.files[path] = self.files.get(path, "") + text

    def glob(self, pattern: str, recursive: bool = False) -> List[str]:
        return sorted(p for p in self.files if fnmatch.fnmatch(p, pattern))

    def patched(self) -> AbstractContextManager[Any]:
        return mock.patch.multiple(ci_machine, read_text=self.read_text, write_text=self.write_text, exists=self.exists, is_file=self.is_file,
                                   read_bytes=self.read_bytes, lines=self.lines, append_text=self.append_text, glob=self.glob)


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

    def test_python_floor_first_line_is_read_in_memory(self) -> None:
        machine = InMemoryMachine({os.path.join("root", "tool"): "#!/usr/bin/env python3\nprint(1)\n"})
        with machine.patched():
            self.assertTrue(python_floor_lint._is_python_file("root", "tool"))  # pyright: ignore[reportPrivateUsage]
            self.assertEqual(b"", python_floor_lint._first_line("root", "absent"))  # pyright: ignore[reportPrivateUsage]

    def test_header_tsv_reads_and_writes_in_memory(self) -> None:
        machine = InMemoryMachine({})
        with machine.patched():
            self.assertEqual([], header_tsv.read("t.tsv", missing_ok=True))
            header_tsv.write("t.tsv", ["a", "b"], [{"a": "x\ty", "b": 2}])
            self.assertEqual("a\tb\nx y\t2\n", machine.files["t.tsv"])
            self.assertEqual([{"a": "x y", "b": "2"}], header_tsv.read("t.tsv"))

    def test_reusable_workflow_inputs_reads_the_workflow_directory_in_memory(self) -> None:
        machine = InMemoryMachine({"wf/a.yml": "on:\n  push:\njobs:\n  j:\n    runs-on: x\n", "wf/notes.txt": "skip"})
        with machine.patched():
            self.assertEqual(["a.yml"], list(reusable_workflow_inputs._workflow_texts("wf")))  # pyright: ignore[reportPrivateUsage]

    def test_pinned_image_tools_read_the_pins_in_memory(self) -> None:
        machine = InMemoryMachine({"pins.tsv": "# c\nbase\timg@sha256:aa\tmirror\n"})
        with machine.patched():
            self.assertEqual(("base", "img@sha256:aa", "mirror"), mirror_pinned_images.rows("pins.tsv")[0])
            self.assertEqual(pull_pinned_image.Pin("img@sha256:aa", "mirror"), pull_pinned_image.read_pin("pins.tsv", "base"))

    def test_http_calls_read_every_tsv_and_append_the_summary_in_memory(self) -> None:
        header = "service\tphase\toutcome\tcount\n"
        machine = InMemoryMachine({"d/1.tsv": header + "tmdb\tp\tok\t2\n", "d/2.tsv": header + "tmdb\tp\tok\t3\n"})
        with machine.patched():
            self.assertEqual({("tmdb", "p", "ok"): 5}, ci_http_calls.read("d"))

    def test_corpus_shape_diff_reads_specs_and_appends_summary_in_memory(self) -> None:
        machine = InMemoryMachine({"b/corpus-shape-recorded-pl-s.txt": "k\tv\tl\twhat\n"})
        with machine.patched():
            self.assertEqual(["s"], list(corpus_shape_diff.specs_of("b", "pl")))
            self.assertEqual(["k\tv\tl\twhat"], corpus_shape_diff._lines_of("b/corpus-shape-recorded-pl-s.txt"))  # pyright: ignore[reportPrivateUsage]

    def test_drift_explorer_reads_the_flips_in_memory(self) -> None:
        text = "\t".join(drift_explorer.FLIP_COLUMNS) + "\npl\t7\tx\ty\n"
        machine = InMemoryMachine({"flips.tsv": text})
        with machine.patched():
            self.assertEqual(drift_explorer.flip_rows("flips.tsv", text), drift_explorer._flip_rows("flips.tsv"))  # pyright: ignore[reportPrivateUsage]

    def test_workflow_ceilings_read_the_workflow_in_memory(self) -> None:
        workflow = "jobs:\n  build:\n    name: build\n    timeout-minutes: 12\n    runs-on: x\n"
        machine = InMemoryMachine({os.path.join("wf", "main.yml"): workflow})
        with machine.patched():
            self.assertEqual([12], [c[2] for c in workflow_ceilings.workflow_ceilings("main.yml", "wf")])
            self.assertEqual([], workflow_ceilings.workflow_ceilings("absent.yml", "wf"))

    def test_workflow_steps_lists_the_files_through_the_machine(self) -> None:
        workflow = os.path.join(workflow_steps.ROOT, ".github/workflows/a.yml")
        action = os.path.join(workflow_steps.ROOT, ".github/actions/x/action.yml")
        with InMemoryMachine({workflow: "", action: ""}).patched():
            self.assertEqual([action, workflow] if action < workflow else [workflow, action], workflow_steps.workflow_files())

    def test_live_drift_reports_are_found_and_read_in_memory(self) -> None:
        machine = InMemoryMachine({"d/a/live-drift-pl.json": '{"country": "pl"}', "d/b/live-drift-de.json": '{"country": "de"}'})
        with machine.patched():
            self.assertEqual({"de": {"country": "de"}, "pl": {"country": "pl"}}, identity_live_drift.reports("d"))

    def test_trend_cache_is_read_in_memory_and_computed_when_absent(self) -> None:
        github = SimpleNamespace(cache_dir="c")
        with InMemoryMachine({os.path.join("c", "k.json"): '{"n": 1}'}).patched(), mock.patch.object(trend_github, "keep_quietly"):
            self.assertEqual({"n": 1}, trend_github.GitHub.cached(github, "k.json", lambda: {"n": 2}))  # pyright: ignore[reportArgumentType]
            self.assertEqual({"n": 2}, trend_github.GitHub.cached(github, "other.json", lambda: {"n": 2}))  # pyright: ignore[reportArgumentType]


if __name__ == "__main__":
    unittest.main()
