#!/usr/bin/env python3
"""The scripts/ci tools that read and write their files through ci_machine (the sparse checkout's one file seam): each
runs here over an in-memory ci_machine, so none reaches the disk itself."""
from __future__ import annotations

import contextlib
import datetime
import fnmatch
import gzip
import io
import json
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
import darwin_sampler  # noqa: E402
import drift_diff  # noqa: E402
import family_flips_report  # noqa: E402
import family_shards  # noqa: E402
import recording_health  # noqa: E402
import coupling_ratchet  # noqa: E402
import coupling_history  # noqa: E402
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
    """ci_machine's file calls over a dict of path -> text (or bytes); directories are the paths' parents."""

    def __init__(self, files: Dict[str, Any], mtimes: Optional[Dict[str, float]] = None) -> None:
        self.files = files
        self.mtimes = mtimes or {}
        self.made: List[str] = []

    def read_text(self, path: str, encoding: Optional[str] = None, errors: Optional[str] = None) -> str:
        data = self.read_bytes(path)
        return data.decode("utf-8", errors or "strict")

    def write_text(self, path: str, text: str, encoding: Optional[str] = None) -> None:
        self.files[path] = text

    def exists(self, path: str) -> bool:
        return path in self.files or self.is_directory(path)

    def is_file(self, path: str) -> bool:
        return path in self.files

    def read_bytes(self, path: str) -> bytes:
        if path not in self.files:
            raise FileNotFoundError(path)
        data = self.files[path]
        return data if isinstance(data, bytes) else data.encode("utf-8")

    def size(self, path: str) -> int:
        return len(self.read_bytes(path))

    def mtime(self, path: str) -> float:
        if path not in self.files:
            raise FileNotFoundError(path)
        return self.mtimes.get(path, 0.0)

    def make_directories(self, path: str) -> None:
        self.made.append(path)

    def is_directory(self, path: str) -> bool:
        return any(p.startswith(path.rstrip("/") + "/") for p in self.files)

    def list_directory(self, directory: str) -> List[str]:
        below = [p[len(directory.rstrip("/")) + 1:] for p in self.files if p.startswith(directory.rstrip("/") + "/")]
        if not below:
            raise FileNotFoundError(directory)
        return sorted({p.split("/", 1)[0] for p in below})

    def walk_files(self, top: str) -> List[Any]:
        directories = sorted({os.path.dirname(p) for p in self.files if p.startswith(top.rstrip("/") + "/")})
        return [(d, sorted(os.path.basename(p) for p in self.files if os.path.dirname(p) == d)) for d in directories]

    def lines(self, path: str, encoding: Optional[str] = None) -> Iterator[str]:
        return iter(self.read_text(path).splitlines(keepends=True))

    def append_text(self, path: str, text: str, encoding: Optional[str] = None) -> None:
        self.files[path] = self.files.get(path, "") + text

    def glob(self, pattern: str, recursive: bool = False) -> List[str]:
        return sorted(p for p in self.files if fnmatch.fnmatch(p, pattern))

    def patched(self) -> AbstractContextManager[Any]:
        return mock.patch.multiple(ci_machine, read_text=self.read_text, write_text=self.write_text, exists=self.exists, is_file=self.is_file,
                                   read_bytes=self.read_bytes, lines=self.lines, append_text=self.append_text, glob=self.glob,
                                   size=self.size, mtime=self.mtime, make_directories=self.make_directories,
                                   is_directory=self.is_directory, list_directory=self.list_directory, walk_files=self.walk_files)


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
            self.assertTrue(python_floor_lint.python_paths(["tool"], lambda path: python_floor_lint._first_line("root", path)) == ["tool"])  # pyright: ignore[reportPrivateUsage]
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
                mock.patch.object(coupling_history, "text_at", return_value="package a.b\n"):
            self.assertEqual("a/src/main/X.scala", coupling_renames.source_of(coupling_history.GitHistory(), "rev", "a.b.X"))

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
            convergence_reuse.cmd_find({"sha": "s"}, ci_machine)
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

    def test_the_darwin_sampler_starts_a_file_with_its_header_and_appends_a_row_a_round(self) -> None:
        machine = InMemoryMachine({"s.tsv": ""})
        host = SimpleNamespace(cpu_ticks=lambda: (1, 2, 3, 4), memsize=lambda: 0, swap=lambda: None, pressure_level=lambda: 0,
                               available_pages=lambda: 1)
        with machine.patched(), mock.patch.object(ci_machine, "wall", return_value=5.0):
            darwin_sampler.darwin_sample("s.tsv", host=host, rounds=2, sleep=lambda _seconds: None)  # pyright: ignore[reportArgumentType]
        header, *rows = machine.files["s.tsv"].splitlines()
        self.assertEqual("\t".join(darwin_sampler.DARWIN_SERIES), header)
        self.assertEqual(2, len(rows))
        self.assertTrue(rows[0].startswith("5\t10\t"))

    def test_the_new_flips_table_is_written_without_quoting_through_the_machine(self) -> None:
        machine = InMemoryMachine({})
        head = {("V", 't"x'): {"country": "de", "seed": "8", "venue": "V", "rawTitle": 't"x', "takes": "a"}}
        with machine.patched():
            drift_diff._write_new("new.tsv", [("V", 't"x')], head)
            self.assertEqual({("V", 't"x')}, set(drift_diff.flips("new.tsv", "8")))
        self.assertEqual("\t".join(drift_diff.NEW_COLUMNS) + '\nde\t8\tV\tt"x\t\t\ta\t\n', machine.files["new.tsv"])
        with machine.patched():
            self.assertEqual([], drift_diff.rows_if_present(""))
            self.assertEqual([("V", 't"x')], drift_diff.allowed("de", drift_diff.rows_if_present("new.tsv")))
            self.assertEqual({}, drift_diff.backlog("de", drift_diff.rows_if_present("missing.tsv")))

    def test_the_family_costs_are_rewritten_from_the_walks_found_under_the_source(self) -> None:
        walk = "family\ttier\tsubsets\tseconds\nf1\tsampled\t3\t9\n"
        machine = InMemoryMachine({"in/a/family-walks-de.tsv": walk, "in/b/family-walks-uk.tsv": walk, "in/b/other.tsv": walk})
        with machine.patched():
            self.assertEqual(["de", "uk"], family_shards.costs("in", "out"))
        self.assertEqual(walk, machine.files["out/family-costs-de.tsv"])
        self.assertNotIn("out/other.tsv", machine.files)

    def test_the_family_flips_report_joins_shards_and_publishes_its_tables_in_memory(self) -> None:
        columns = family_flips_report.BACKLOG_COLUMNS
        shard = "\t".join(columns) + "\n" + "\t".join(["drift", "de", "1", "", "V", "T", "a", "d", "o", "n [t] f rules: r1"]) + "\n"
        machine = InMemoryMachine({"in/x/identity-family-de-1of1/family-flips-de.tsv": shard})
        with machine.patched():
            summary = family_flips_report.report("in", {"de": 1}, "prev", "out")
        self.assertIn("| de | 1 | 1 | baseline |", summary)
        self.assertEqual(["out"], machine.made)
        self.assertEqual({"in/x/identity-family-de-1of1/family-flips-de.tsv", "out/family-flips-de.tsv", "out/family-flips-ranked.tsv",
                          "out/family-flips-new.tsv"}, set(machine.files))

    def test_the_recording_health_manifest_and_outputs_go_through_the_machine(self) -> None:
        entry = gzip.compress(b"BYTES https://www.a.example/x\nfailed\n9000000\n403\nGET\nHTTP 403")
        machine = InMemoryMachine({"t/www.a.example/p/r1": "{}", "t/www.a.example/p/r2": "{}", "t/.enrichment-cache/ab/cd/e.entry": entry,
                                   "t/.hidden/x": "{}"},
                                  {"t/www.a.example/p/r1": 100.0, "t/www.a.example/p/r2": 5000.0})
        with machine.patched():
            counts = recording_health.manifest("t", 1000.0)["origins"]["www.a.example"]
            self.assertEqual((2, 1, 1), (counts["tree"], counts["answered"], counts["refused"]))
            with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                recording_health.main(["t", "--since", "1000", "--write", "m.json", "--summary", "sum.md"])
                self.assertEqual(0, recording_health.main(["t", "--since", "1000", "--previous", "m.json"]))
            self.assertEqual("www.a.example", next(iter(json.loads(machine.files["m.json"])["origins"])))
        self.assertIn("www.a.example", machine.files["sum.md"])

    def test_an_entry_that_is_not_gzip_is_no_failure_and_a_missing_tree_is_unreadable(self) -> None:
        machine = InMemoryMachine({"t/www.a.example/p/r1": "{}", "t/.enrichment-cache/e.entry": b"not gzip"})
        with machine.patched():
            self.assertEqual(0, recording_health.manifest("t", 0.0)["origins"]["www.a.example"]["refused"])
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(2, recording_health.main(["absent", "--since", "0"]))


if __name__ == "__main__":
    unittest.main()
