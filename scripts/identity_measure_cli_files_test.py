#!/usr/bin/env python3
"""The reuse store, the collected artifacts, the cached answers and the footprint's files of identity-measure, over
in-memory files (the black-box suites, identity_measure_cli_test.py and _reuse_test.py, run the real tool over real
directories)."""
from __future__ import annotations

import gzip
import io
import os
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from typing import Dict, Optional, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from identity_measure_cli_context import Context  # noqa: E402
from identity_measure_cli_collect import first_base, phase_lines, takes_files  # noqa: E402
from file_content import has_content  # noqa: E402
from identity_measure_cli_footprint import Footprint, write_files  # noqa: E402
from identity_measure_cli_options import Options  # noqa: E402
from identity_measure_cli_paths import (TakePaths, artifact_directories, named_recording, read_entry, stored_bases,  # noqa: E402
                                        write_entry)
from identity_measure_cli_results import Results, read_stripped, table_bytes, tooling_paths  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

CACHE = "/home/.cache/kinowo-identity"


class Said:
    """A runner whose every command succeeds, answering `stdout`; one naming `missing` among its arguments fails."""

    def __init__(self, stdout: str = "", missing: str = "") -> None:
        self.stdout, self.missing = stdout, missing

    def run(self, command: tool_process.Command) -> int:
        return self.capture(command).code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        failed = bool(self.missing) and self.missing in command.argv
        return tool_process.Captured(1 if failed else 0, "" if failed else self.stdout, "")


def context(files: Files, stdout: str = "") -> Context:
    env: Dict[str, str] = {"HOME": "/home"}
    return Context(Options(), env, Said(stdout), "/scratch", ManualClock(wall=1000.0), files)


class ReuseStoreTest(unittest.TestCase):
    def setUp(self) -> None:
        self.clock = [100.0]
        self.files = Files.in_memory(now=lambda: self.clock[0])

    def test_a_stored_measurement_is_read_back_and_the_bases_come_newest_first(self) -> None:
        write_entry(self.files, "/reuse/change", "old", "7\thead1\t5\n")
        self.clock[0] = 200.0
        write_entry(self.files, "/reuse/change", "new", "8\thead2\t6\n")
        self.assertEqual(["new", "old"], stored_bases(self.files, "/reuse/change"))
        self.assertEqual(("8", "head2", 6), read_entry(self.files, "/reuse/change/new"))

    def test_a_change_with_no_directory_has_no_bases_and_a_hidden_file_is_no_base(self) -> None:
        self.assertEqual([], stored_bases(self.files, "/reuse/none"))
        self.files.write_text("/reuse/c/.tmp", "x")
        self.assertEqual([], stored_bases(self.files, "/reuse/c"))

    def test_a_run_holds_the_countries_its_artifacts_directories_name_unless_one_names_its_recording(self) -> None:
        ctx = context(self.files)
        ctx.state.countries = "pl,uk"
        paths = TakePaths(ctx)
        artifacts = ctx.measured("9", "artifacts")
        self.assertFalse(paths.holds_every_country("9"))
        self.files.write_text(ctx.measured("9", "downloaded"), "")
        for cc in ("pl", "uk"):
            self.files.write_text(f"{artifacts}/identity-takes-{cc}/recording.txt", "pinned\n")
        self.files.write_text(f"{artifacts}/loose.txt", "x")
        self.assertEqual(["identity-takes-pl", "identity-takes-uk"], artifact_directories(self.files, artifacts))
        self.assertFalse(named_recording(self.files, f"{artifacts}/identity-takes-pl/nothing.txt"))
        self.assertTrue(paths.holds_every_country("9"))
        self.files.write_text(f"{artifacts}/identity-takes-pl/recording.txt", "named 123\n")
        self.assertTrue(named_recording(self.files, f"{artifacts}/identity-takes-pl/recording.txt"))
        self.assertFalse(paths.holds_every_country("9"))

    def test_a_stored_run_whose_commits_this_clone_no_longer_holds_answers_nothing(self) -> None:
        ctx = Context(Options(), {"HOME": "/home"}, Said(missing="cat-file"), "/scratch", ManualClock(wall=1000.0), self.files)
        ctx.state.countries = "pl"
        self.files.write_text(ctx.measured("9", "downloaded"), "")
        self.files.write_text(f"{ctx.measured('9', 'artifacts')}/identity-takes-pl/recording.txt", "pinned\n")
        paths = TakePaths(ctx)
        stored = ("9", "h0", 999)
        self.assertFalse(paths.answers("b0", stored, "base", "head", "/patterns"))
        self.assertTrue(TakePaths(context(self.files)).holds_commits("b0", "h0"))

    def test_the_take_paths_of_a_ref_are_written_once_into_a_scratch_directory_of_their_own(self) -> None:
        ctx = context(self.files, "src/\n")
        paths = TakePaths(ctx)
        first = paths.patterns("HEAD")
        assert first is not None
        self.assertEqual(first, paths.patterns("HEAD"))
        self.assertEqual("/scratch/1/patterns", first)
        self.assertTrue(self.files.is_file(first))


class CollectedArtifactsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.ctx = context(self.files)

    def test_each_takes_directory_with_the_file_is_listed_sorted_and_a_missing_root_lists_none(self) -> None:
        self.files.write_text("/dl/identity-takes-uk/timings.tsv", "x")
        self.files.write_text("/dl/identity-takes-pl/timings.tsv", "x")
        self.files.write_text("/dl/identity-takes-de/other.tsv", "x")
        self.files.write_text("/dl/elsewhere/timings.tsv", "x")
        self.assertEqual(["/dl/identity-takes-pl/timings.tsv", "/dl/identity-takes-uk/timings.tsv"],
                         takes_files(self.files, "/dl", "timings.tsv"))
        self.assertEqual([], takes_files(self.files, "/none", "timings.tsv"))
        self.assertEqual(2, len(phase_lines(self.files, "/dl")))

    def test_the_base_of_a_run_is_the_first_line_of_its_first_artifacts_base_note(self) -> None:
        self.assertIsNone(first_base(self.ctx, "5"))
        self.files.write_text(self.ctx.measured("5", "artifacts", "identity-takes-pl", "base.txt"), "abc123\nmore\n")
        self.assertEqual("abc123", first_base(self.ctx, "5"))


class CachedAnswerTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.ctx = context(self.files, "a commit\n")

    def test_a_cached_answer_leaves_the_countries_that_moved_beside_its_run(self) -> None:
        stored = {"run": "77", "verdict": 0, "table": "TABLE\n", "moved": "pl,uk", "stored_at": 900}
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            self.assertEqual(0, Results(self.ctx).answer("full", stored, 900))
        self.assertEqual("pl,uk", read_stripped(self.files, self.ctx.measured("cached-77", "moved")))

    def test_a_missing_note_reads_as_none_and_a_missing_transient_as_no_numbers(self) -> None:
        self.assertEqual("", read_stripped(self.files, self.ctx.measured("12", "absent")))
        self.assertEqual({}, Results(self.ctx).transient("12"))

    def test_the_table_size_is_nothing_when_none_is_named(self) -> None:
        self.files.write_text("/t/table.txt", "four")
        self.assertEqual((4, 0), (table_bytes(self.files, "/t/table.txt"), table_bytes(self.files, "")))

    def test_the_tooling_covers_the_checkouts_takes_check_scripts_through_the_globs(self) -> None:
        here = Files.here()
        keyed = tooling_paths(here)
        self.assertIn("scripts/ci/identity_takes_check.py", keyed)


class ContextFilesTest(unittest.TestCase):
    def test_the_git_object_shown_is_written_into_its_file_and_the_table_into_its_own(self) -> None:
        files = Files.in_memory()
        ctx = context(files, "judged\n")
        self.assertTrue(ctx.show_into("HEAD:x", "/out/j.tsv"))
        self.assertEqual("judged\n", files.read_text("/out/j.tsv"))
        self.assertEqual("/scratch/1", ctx.scratch_dir())
        self.assertTrue(files.is_dir("/scratch/1"))


class FootprintFilesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def test_a_trace_is_usable_when_it_is_a_file_with_bytes(self) -> None:
        self.assertFalse(has_content(self.files, "/t/pl.gz"))
        self.files.write_bytes("/t/pl.gz", b"")
        self.assertFalse(has_content(self.files, "/t/pl.gz"))
        self.files.write_bytes("/t/pl.gz", b"x")
        self.assertTrue(has_content(self.files, "/t/pl.gz"))

    def test_the_proved_files_are_written_under_the_output_directory_with_their_directories(self) -> None:
        write_files(self.files, "/out", {"base.txt": "b", "pl/rows.tsv": "r"})
        self.assertEqual(["b", "r"], [self.files.read_text("/out/base.txt"), self.files.read_text("/out/pl/rows.tsv")])


class DownloadingGithub:
    """A GitHub whose download writes `payload` (None: fails) into the in-memory files at the asked path."""

    def __init__(self, files: Files, payload: Optional[bytes]) -> None:
        self.files, self.payload = files, payload

    def download(self, release: str, asset: str, dest: str, timeout: float) -> bool:
        if self.payload is None:
            return False
        self.files.write_bytes(dest, self.payload)
        return True


class TraceDownloadTest(unittest.TestCase):
    """The footprint's trace cache: one layer of the asset's gzip unpacked in memory, written whole, no part files."""

    def footprint(self, payload: Optional[bytes]) -> Tuple[Footprint, Files]:
        files = Files.in_memory()
        ctx = context(files)
        ctx.github = DownloadingGithub(files, payload)  # type: ignore[assignment]
        return Footprint(ctx, TakePaths(ctx), Results(ctx)), files

    def test_a_downloaded_trace_is_the_assets_gzip_layer_unpacked_and_leaves_no_part_file_behind(self) -> None:
        inner = gzip.compress(b'{"reading": 1}\n')  # the cached trace is itself a .jsonl.gz
        tool, files = self.footprint(gzip.compress(inner))
        self.assertTrue(tool.download("takes-trace-pl-x-p1.gz", "/cache/pl.jsonl.gz"))
        self.assertEqual(inner, files.read_bytes("/cache/pl.jsonl.gz"))
        self.assertEqual(["pl.jsonl.gz"], files.list("/cache"))

    def test_a_failed_or_truncated_download_leaves_no_trace_and_no_part_file(self) -> None:
        for payload in (None, gzip.compress(b"whole")[:-8]):
            tool, files = self.footprint(payload)
            self.assertFalse(tool.download("takes-trace-pl-x-p1.gz", "/cache/pl.jsonl.gz"))
            self.assertFalse(files.exists("/cache/pl.jsonl.gz"))
            self.assertEqual([], files.list("/cache") if files.is_dir("/cache") else [])


if __name__ == "__main__":
    unittest.main()
