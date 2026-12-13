#!/usr/bin/env python3
"""The scripts/ci tools that read and write their files through ci_machine (the sparse checkout's one file seam): each
runs here over an in-memory ci_machine, so none reaches the disk itself."""
from __future__ import annotations

import contextlib
import datetime
import fnmatch
import io
import os
import sys
import unittest
from contextlib import AbstractContextManager
from types import SimpleNamespace
from typing import Any, Dict, Iterator, List, Optional
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import convergence_paths  # noqa: E402
import convergence_reuse  # noqa: E402
import gh_bounded  # noqa: E402
import wait_out_registry_outage  # noqa: E402
import convergence_forge  # noqa: E402
import coupling_ratchet  # noqa: E402
import coupling_renames  # noqa: E402
import coupling_rows  # noqa: E402
import coupling_verdicts  # noqa: E402
import gating_checks  # noqa: E402
import js_quality_ratchet  # noqa: E402
import ci_http_calls  # noqa: E402
import corpus_shape_diff  # noqa: E402
import drift_explorer  # noqa: E402
import header_tsv  # noqa: E402
import identity_live_drift  # noqa: E402
import mirror_pinned_images  # noqa: E402
import precommit_share  # noqa: E402
import pull_pinned_image  # noqa: E402
import retype_rules  # noqa: E402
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

    def test_coupling_verdicts_are_recorded_from_the_collaborators_in_memory(self) -> None:
        machine = InMemoryMachine({"fanouts.tsv": "a.B\t1\n", "collab.tsv": "a.B\tcollaborator\twhy\n"})
        with machine.patched(), mock.patch.object(coupling_verdicts, "update", return_value=([], [])), \
                mock.patch.object(coupling_verdicts.baseline_ratchet, "say_rises", return_value=False):
            self.assertEqual(0, coupling_verdicts.update_all("cur.tsv", "base.tsv", "fanouts.tsv", "collab.tsv"))
        self.assertEqual(coupling_verdicts.verdict_file({"a.B": coupling_verdicts.COLLABORATOR}), machine.files[coupling_verdicts.VERDICTS_PATH])

    def test_coupling_refs_read_the_current_baseline_in_memory(self) -> None:
        machine = InMemoryMachine({"cur.tsv": "fanout\ta.B\t10\n", "fanouts.tsv": "a.B\t10\ta.C,a.D\n"})
        out = io.StringIO()
        with machine.patched(), contextlib.redirect_stdout(out):
            self.assertEqual(0, coupling_ratchet.refs("cur.tsv", "fanouts.tsv"))
        self.assertEqual("a.B\ta.C\na.B\ta.D\n", out.getvalue())

    def test_retype_definitions_come_from_the_machine_runner(self) -> None:
        done = SimpleNamespace(stdout="  final class Order\nval x = Order\n")
        with mock.patch.object(ci_machine, "run", return_value=done) as run:
            self.assertEqual(["  final class Order"], retype_rules.defines("rev", "Order"))
        self.assertEqual("grep", run.call_args.args[0][1])

    def test_pure_move_lookup_and_source_search_use_the_machine_runner(self) -> None:
        done = SimpleNamespace(stdout="rev:a/src/main/X.scala\n", returncode=0)
        with mock.patch.object(ci_machine, "run", return_value=done), \
                mock.patch.object(coupling_renames, "file_at", return_value="package a.b\n"):
            self.assertEqual("a/src/main/X.scala", coupling_renames.source_of("rev", "a.b.X"))

    def test_precommit_share_runs_commands_through_the_machine(self) -> None:
        with mock.patch.object(ci_machine, "run") as run:
            precommit_share.run(["tool", "arg"], {"A": "1"})
        run.assert_called_once_with(["tool", "arg"], stdout=ci_machine.PIPE, env={"A": "1"})

    def test_find_measures_the_window_from_the_machine_clock(self) -> None:
        runs = {"workflow_runs": [{"id": 7, "created_at": "2026-01-01T00:00:00Z"}]}
        found = io.StringIO()
        with mock.patch.object(ci_machine, "wall", return_value=datetime.datetime(2026, 1, 1, 1, tzinfo=datetime.timezone.utc).timestamp()), \
                mock.patch.object(convergence_reuse, "key", return_value="k"), mock.patch.object(convergence_reuse, "gh", return_value=runs), \
                mock.patch.object(convergence_reuse, "repo", return_value="o/r"), mock.patch.object(convergence_reuse, "_is_source", return_value=True), \
                contextlib.redirect_stdout(found):
            convergence_reuse.cmd_find({"sha": "s"})  # pyright: ignore[reportArgumentType]
        self.assertEqual("7\n", found.getvalue())

    def test_convergence_paths_follow_references_and_write_the_block_in_memory(self) -> None:
        machine = InMemoryMachine({"r/.github/workflows/w.yml": "run: scripts/ci/tool.sh && scripts/ci/w*.sh\n", "r/scripts/ci/tool.sh": "#!/bin/sh\n",
                                   "r/scripts/ci/wide.sh": "#!/bin/sh\n", "r/.github/convergence-paths.txt": "# hand\n"})
        with machine.patched():
            self.assertEqual({"scripts/ci/tool.sh", "scripts/ci/wide.sh"}, convergence_paths.referenced_by("r", ".github/workflows/w.yml"))
            self.assertEqual(0, convergence_paths.main(["--root", "r", "--write"]))
        self.assertIn("# hand\n", machine.files["r/.github/convergence-paths.txt"])
        self.assertIn(convergence_paths.BEGIN, machine.files["r/.github/convergence-paths.txt"])

    def test_gh_runs_through_the_machine_with_its_input_cwd_and_bound(self) -> None:
        done = SimpleNamespace(stdout="out", returncode=0, stderr="")
        with mock.patch.object(ci_machine, "run", return_value=done) as run:
            self.assertEqual("out", gh_bounded.gh(["api"], input="in", cwd="d", timeout=5))
        run.assert_called_once_with(["gh", "api"], capture_output=True, input_text="in", cwd="d", timeout=5)

    def test_registry_wait_probes_and_sleeps_through_the_machine(self) -> None:
        answers = [SimpleNamespace(stdout="503\n"), SimpleNamespace(stdout="200\n")]
        with mock.patch.object(ci_machine, "run", side_effect=answers), mock.patch.object(ci_machine, "sleep") as sleep, \
                mock.patch.object(ci_machine, "monotonic", side_effect=[0.0, 1.0, 2.0, 9.0]), \
                contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual("200", wait_out_registry_outage.wait_for("h", "lost", 600.0, 7.0)[0])
        sleep.assert_called_once_with(7.0)

    def test_the_convergence_pair_is_read_through_the_machine_runner(self) -> None:
        pin = SimpleNamespace(stdout="corpus-1 extra\n")
        fills = SimpleNamespace(stdout="b a\n")
        with mock.patch.object(ci_machine, "run", side_effect=[pin, fills]) as run:
            self.assertEqual("corpus-1 extra a b", convergence_forge.pair_of("pl"))
        self.assertEqual(["fills", "pl", "corpus-1"], run.call_args_list[1].args[0][2:])


if __name__ == "__main__":
    unittest.main()
