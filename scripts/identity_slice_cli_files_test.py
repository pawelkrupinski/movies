#!/usr/bin/env python3
# script-test-reads: scripts/identity_slice*.py scripts/identity-slice-tool-files.txt scripts/lib/*.py
"""identity-slice's file reads and writes, over the in-memory Files its Context carries (scripts/identity_slice_cli_*.py):
the cache keys' hashes, the work directory, the takes read back, the side-by-side summary, the drift replay's logs, the
inputs and coverage files a mode reads and the directory a path flag must name."""
from __future__ import annotations

import io
import os
import sys
import unittest
from typing import Dict
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_context as context  # noqa: E402  (puts scripts/lib on the path)
import identity_slice_cli_drift as drift  # noqa: E402
import identity_slice_cli_flow as flow  # noqa: E402
import identity_slice_cli_keys as keys  # noqa: E402
import identity_slice_cli_modes as modes  # noqa: E402
import identity_slice_cli_options as options  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

REPO = context.REPO


class NoRunner:
    def run(self, command: tool_process.Command) -> int:
        raise AssertionError(command.argv)

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        raise AssertionError(command.argv)


def context_over(files: Files, o: options.Options = options.Options(), env: Dict[str, str] | None = None) -> context.Context:
    return context.Context(o, env or {}, NoRunner(), files)


class KeysTest(unittest.TestCase):
    def test_each_listed_file_is_hashed_by_its_content_and_an_unreadable_one_is_left_out(self) -> None:
        files = Files.in_memory()
        files.write_text(f"{REPO}/a.txt", "a")
        out = keys.Keys(context_over(files)).hash_each(b"a.txt\0missing\0\0")
        self.assertEqual(b"86f7e437faa5a7fce15d1ddcb9eaeaea377667b8  a.txt\n", out)

    def test_the_tool_files_are_hashed_and_a_missing_one_is_said_on_stderr(self) -> None:
        files = Files.in_memory()
        files.write_text(f"{REPO}/here", "a")
        said = io.StringIO()
        with mock.patch.object(keys, "TOOL_FILES", ["here", "gone"]), mock.patch.object(sys, "stderr", said):
            out = keys.Keys(context_over(files)).tool_files_hashed()
        self.assertEqual(b"86f7e437faa5a7fce15d1ddcb9eaeaea377667b8  here\n", out)
        self.assertEqual("shasum: gone: No such file or directory\n", said.getvalue())

    def test_the_results_dir_is_keyed_by_the_filed_answers_file_content_or_none(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/families.json.gz", "a")
        held = options.Options(families="/work/families.json.gz")
        absent = options.Options(families="/work/none.json.gz")
        cache = context_over(files, held).cache
        self.assertEqual(f"{cache}/slice/9/results/code-86f7e437", keys.Keys(context_over(files, held)).results_of("code", "9"))
        self.assertEqual(f"{cache}/slice/9/results/code-none", keys.Keys(context_over(files, absent)).results_of("code", "9"))
        self.assertEqual("", keys.Keys(context_over(files, options.Options(families="/work/families.json.gz", fresh=True))).results_of("code", "9"))


class FlowTest(unittest.TestCase):
    def test_takes_are_each_listings_key_and_film_sorted_without_the_header(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/0.tsv", "header\nk1\tv1\tx\tx\tfilm B\nk0\tv0\tx\tx\tfilm A\n")
        self.assertEqual(["v0\tfilm A", "v1\tfilm B"], flow.takes(files, "/work/0.tsv"))

    def test_the_work_directory_is_made_on_the_disk_and_removed_whole(self) -> None:
        files = Files.in_memory()
        ctx = context_over(files)
        ctx.work = files.disk.make_scratch("identity-slice.")
        files.write_text(ctx.path("0.tsv"), "x")
        flow.Flow(ctx, "keeper").clean_up()
        self.assertFalse(files.exists(ctx.work))

    def test_a_cat_puts_the_files_bytes_on_stdout(self) -> None:
        files = Files.in_memory()
        files.write_bytes("/work/0.txt", b"trace\n")
        out = io.TextIOWrapper(io.BytesIO())
        with mock.patch.object(sys, "stdout", out):
            context.cat(files, "/work/0.txt")
            out.flush()
            self.assertEqual(b"trace\n", out.buffer.getvalue())  # type: ignore[attr-defined]


class ModesTest(unittest.TestCase):
    def test_the_two_summaries_are_set_side_by_side_and_equal_bytes_are_told_from_different_ones(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/a", "== cluster\nnoise\nTAKE x\n")
        files.write_text("/work/b", "== cluster\nTAKE y\n")
        said = io.StringIO()
        with mock.patch.object(sys, "stdout", said):
            modes.side_by_side(files, "/work/a", "/work/b", "A", "B", "24")
        self.assertEqual(f"{'A':<10} | B\n{'== cluster':<10} | == cluster\n{'TAKE x':<10} | TAKE y\n", said.getvalue())
        self.assertFalse(modes.same_bytes(files, "/work/a", "/work/b"))
        self.assertTrue(modes.same_bytes(files, "/work/a", "/work/a"))

    def test_the_recording_an_inputs_file_names_is_read_and_none_when_there_is_no_file(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/de.inputs", "other\t1\nrecording\t777\n")
        self.assertEqual(("777", ""), (modes.recording_named(files, "/work/de.inputs"), modes.recording_named(files, "/work/x")))

    def test_the_moment_a_coverage_was_recorded_is_read_and_unknown_when_unreadable(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/cov.json", '{"recordedAt": "2026-12-01T00:00:00Z"}')
        files.write_text("/work/bad.json", "{")
        self.assertEqual(["2026-12-01T00:00:00Z", "", ""], [modes.recorded_at(files, p) for p in
                                                           ("/work/cov.json", "/work/bad.json", "/work/none.json")])


class DriftTest(unittest.TestCase):
    def test_the_verdict_is_the_last_line_of_the_replays_output_and_its_logs_are_searched_for_a_cause(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/drift.out", "## DRIFT VERDICT: RED\n## DRIFT VERDICT: CLEAN\n")
        files.write_text("/work/drift.log", "java.lang.OutOfMemoryError\n")
        self.assertEqual("CLEAN", drift.verdict_of(files, "/work/drift.out"))
        self.assertEqual("", drift.text_of(files, "/work/missing"))
        self.assertTrue(drift.mentions(files, "OutOfMemoryError", "/work/missing", "/work/drift.log"))
        self.assertFalse(drift.mentions(files, "OutOfMemoryError", "/work/drift.out"))


class PathFlagTest(unittest.TestCase):
    def test_a_path_flag_names_an_existing_directory_made_absolute_or_is_refused(self) -> None:
        files = Files.in_memory()
        files.make_directories("/out")
        env = {"PWD": "/nowhere"}
        with mock.patch.object(options, "logical_cwd", return_value="/"):
            self.assertEqual("/out/keep.tsv", options.path_flag("--out", "out/keep.tsv", env, files))
            with self.assertRaises(options.Usage) as refused:
                options.path_flag("--out", "gone/keep.tsv", env, files)
        self.assertIn("--out gone/keep.tsv: no directory gone", str(refused.exception))


if __name__ == "__main__":
    unittest.main()
