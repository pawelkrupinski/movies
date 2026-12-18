#!/usr/bin/env python3
"""The convergence tools' file work over in-memory `Files` (a Step's `files`), no real disk and no `gh`: the fill's gap
list (an origin's refusals dropped) and its fold (made in a scratch directory that is gone after), the publish step's
markers, boot check and pinned-copy link, the pin guard's findings and archive staging, the setup's recorded pair, the
staged tree moved in and the files counted, and the enrichment tree restore's archives. (The tools themselves, black-box,
are convergence_fill_test.py, convergence_publish_test.py, convergence_setup_test.py, restore_enrichment_tree_test.py.)"""
from __future__ import annotations

import datetime
import io
import os
import pathlib
import sys
import unittest
from typing import List, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import convergence_fill  # noqa: E402
import convergence_fill_folds as folds  # noqa: E402
import convergence_publish  # noqa: E402
import convergence_publish_pin as pin  # noqa: E402
import convergence_release  # noqa: E402
import convergence_setup  # noqa: E402
import convergence_setup_unpack  # noqa: E402
import restore_enrichment_tree  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files, InMemoryDisk  # noqa: E402


class ScriptedRunner:
    """Records every command; each answers `code` with `stdout`."""

    def __init__(self, code: int = 0, stdout: str = "") -> None:
        self.seen: List[List[str]] = []
        self.code, self.stdout = code, stdout

    def run(self, command: tool_process.Command) -> int:
        self.seen.append(list(command.argv))
        return self.code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.seen.append(list(command.argv))
        return tool_process.Captured(self.code, self.stdout, "")


CLOCK = lambda: datetime.datetime(2026, 1, 2, 3, 4, 5, tzinfo=datetime.timezone.utc)  # noqa: E731


def fill_of(files: Files, runner: Optional[ScriptedRunner] = None, env: Optional[dict[str, str]] = None) -> convergence_fill.Fill:
    return convergence_fill.Fill({"FIXTURE_RELEASE_TAG": "t", **(env or {})}, runner or ScriptedRunner(), io.StringIO(), CLOCK, files)


class FillFilesTest(unittest.TestCase):
    def test_pack_makes_the_archives_directory_and_a_fill_that_fetched_nothing_packs_none(self) -> None:
        files = Files.in_memory()
        files.write_text("fetched/a/page.html", "x")
        runner = ScriptedRunner(0, "1.0M\t/x")
        fill = fill_of(files, runner)
        self.assertEqual(0, fill.pack("fetched", "out/deep/fill.tar.zst"))
        self.assertTrue(files.is_dir("out/deep"))
        self.assertIn("packed 1 fetched file(s) into out/deep/fill.tar.zst (1.0M)", fill.out.getvalue())  # type: ignore[attr-defined]
        files.make_directories("empty")
        self.assertEqual(0, fill.pack("empty", "none/fill.tar.zst"))
        self.assertFalse(files.exists("none"))

    def test_unpack_makes_the_downloads_and_stage_directories(self) -> None:
        files = Files.in_memory()
        fill = fill_of(files)
        self.assertEqual(0, fill.unpack("stage", "fill-us-1-2.tar.zst"))
        self.assertTrue(files.is_dir("stage") and files.is_dir("stage.fills"))

    def test_a_quiet_fill_says_nothing_where_the_loud_one_does(self) -> None:
        fill = fill_of(Files.in_memory())
        fill.quietly().say("set aside")
        fill.say("kept")
        self.assertEqual("kept\n", fill.out.getvalue())  # type: ignore[attr-defined]


class ParityTest(unittest.TestCase):
    """The rewrites kept to what the code they replaced did, against that code on a real file."""

    GAPS = "a\tGET\r\nb\tGET\nc\t\rGET\rd\tGET\n\xe9\tGET\nno-tab\r\n"

    def test_the_refused_gap_rewrite_and_count_are_byte_identical_to_the_open_based_original(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "gaps.tsv")
            with open(path, "wb") as f:
                f.write(self.GAPS.encode("utf-8"))
            keys = {"a", "\xe9"}
            with open(path) as f:  # the original: universal newlines, lines kept as iterated
                old_count = folds.count_tabbed(f)
            with open(path) as f:
                old_kept = folds.without_keys(f, keys)
            with open(path, "w") as f:
                f.writelines(old_kept)
            old_bytes = pathlib.Path(path).read_bytes()
            with open(path, "wb") as f:
                f.write(self.GAPS.encode("utf-8"))
            files = Files.here()
            self.assertEqual(old_count, folds.tabbed(files, path))
            files.write_text(path, "".join(folds.without_keys(folds.file_lines(files, path), keys)))
            self.assertEqual(old_bytes, pathlib.Path(path).read_bytes())

    def test_named_counts_files_and_directories_alike_and_enters_no_link(self) -> None:
        files = Files.in_memory()
        files.write_text("cache/one.entry", "")
        files.write_text("cache/deep.entry/inner.entry", "")
        files.write_text("cache/linked/x.entry", "")
        assert isinstance(files.disk, InMemoryDisk)
        files.disk.links.add(files.path("cache/linked"))
        files.write_text("cache/other.txt", "")
        self.assertEqual(3, convergence_setup_unpack.named(files, "cache", ".entry"))

    def test_a_dotfile_among_the_archives_is_no_archive(self) -> None:
        files = Files.in_memory()
        files.write_text("stage.archive/.hidden.tar.zst", "")
        files.write_text("stage.archive/enrichment-us.tar.gz", "")
        restore = restore_enrichment_tree.Restore("us", "record", "stage", {}, ScriptedRunner(), files)
        self.assertEqual(([], ["enrichment-us.tar.gz"]), (restore.archived(".tar.zst"), restore.archived()))

    def test_the_quiet_fill_keeps_none_of_what_it_says(self) -> None:
        quiet = fill_of(Files.in_memory()).quietly()
        quiet.say("lots of fill output")
        self.assertFalse(hasattr(quiet.out, "getvalue"))
        self.assertIsInstance(quiet.out, convergence_release.Discard)


class FakeRelease:
    """convergence_fill_folds.Release: what the gap list and the fold read and write, all in memory."""

    def __init__(self, files: Files, lists: dict[str, List[str]], contents: dict[str, str]) -> None:
        self.env = {"CONVERGENCE_FILL_FOLD_AT": "1"}
        self.runner = ScriptedRunner()
        self.files = files
        self.lists, self.contents = lists, contents
        self.said: List[str] = []
        self.packed_in: List[str] = []

    def tag(self) -> str:
        return "t"

    def say(self, line: str) -> None:
        self.said.append(line)

    def named(self, prefix: str, code: str, corpus: str, ext: str) -> List[str]:
        return self.lists.get(prefix, [])

    def assets(self) -> Optional[List[str]]:
        return ["fill-us-1-9-folded.tar.zst"]

    def download(self, *args: str, quiet: bool = False, attempts: Optional[str] = None) -> bool:
        target = args[args.index("--output") + 1]
        self.files.write_text(target, self.contents[args[args.index("--pattern") + 1]])
        return True

    def unpack(self, stage: str, *fills: str) -> int:
        self.packed_in.append(stage)
        self.files.make_directories(stage)
        return 0

    def pack(self, directory: str, archive: str) -> int:
        return 0

    def quietly(self) -> "FakeRelease":
        return self

    def capture_of(self, argv: Sequence[str]) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(list(argv), self.env))


class FoldFilesTest(unittest.TestCase):
    def test_gaps_lists_the_newest_less_what_an_origin_refused(self) -> None:
        files = Files.in_memory()
        release = FakeRelease(files, {"refetch": ["r1.tsv"], "refused": ["x1.tsv", "x2.tsv"]},
                              {"r1.tsv": "a\tGET\nb\tGET\nc\tGET\n", "x1.tsv": "a\trefused\n", "x2.tsv": "c\trefused\n"})
        self.assertEqual(0, folds.gaps(release, "us", "1", "gaps.tsv"))
        self.assertEqual("b\tGET\n", files.read_text("gaps.tsv"))
        self.assertEqual(["1"], release.said)
        self.assertEqual("a\trefused\nc\trefused\n", files.read_text("gaps.tsv.refused"))

    def test_gaps_with_no_refetch_list_is_an_empty_file(self) -> None:
        files = Files.in_memory()
        release = FakeRelease(files, {}, {})
        folds.gaps(release, "us", "1", "gaps.tsv")
        self.assertEqual(("", ["0"]), (files.read_text("gaps.tsv"), release.said))

    def test_a_fold_works_in_a_scratch_directory_that_is_gone_after_it(self) -> None:
        files = Files.in_memory()
        release = FakeRelease(files, {"fill": ["fill-us-1-5.tar.zst", "fill-us-1-6.tar.zst"]}, {})
        self.assertEqual(0, folds.fold(release, "us", "1"))
        self.assertEqual(1, len(release.packed_in))
        self.assertFalse(files.exists(os.path.dirname(release.packed_in[0])))
        self.assertIn("folded 2 fill(s) of pair us-1 into fill-us-1-6-0-folded.tar.zst", release.said)


class PublishFilesTest(unittest.TestCase):
    def publish(self, files: Files, env: Optional[dict[str, str]] = None) -> convergence_publish.Publish:
        return convergence_publish.Publish({"FIXTURE_RELEASE_TAG": "t", **(env or {})}, ScriptedRunner(), io.StringIO(), CLOCK, files)

    def test_a_marker_is_the_corpus_run_the_recorded_time_and_a_suffix(self) -> None:
        files = Files.in_memory()
        step = self.publish(files, {"KINOWO_CONVERGENCE_CORPUS_RUN": "9", "KINOWO_CONVERGENCE_CORPUS_RECORDED_AT": "T"})
        step.write_marker("m.txt", " tree")
        self.assertEqual("9 T tree\n", files.read_text("m.txt"))

    def test_the_boot_check_reads_the_log_by_line_and_a_missing_log_is_no_boot(self) -> None:
        files = Files.in_memory()
        step = self.publish(files)
        files.write_text("convergence.log", "noise\n[us] boot complete\n")
        self.assertEqual([True, False, False], [step.boot_completed("us", "convergence.log"), step.boot_completed("pl", "convergence.log"),
                                                step.boot_completed("us", "absent.log")])

    def test_the_pinned_copy_is_linked_beside_the_archive_and_uploaded_with_it(self) -> None:
        files = Files.in_memory()
        files.write_bytes("enrichment-upload/enrichment-us.tar.zst", b"tree")
        step = self.publish(files, {"KINOWO_CONVERGENCE_CORPUS_RUN": "9"})
        files.write_text("convergence.log", "[us] boot complete\n")
        self.assertEqual(0, step.tree("us", "true", "convergence.log"))
        self.assertEqual(b"tree", files.read_bytes("enrichment-upload/enrichment-us-9.tar.zst"))
        uploads = [c for c in step.runner.seen if "upload" in c]  # type: ignore[attr-defined]
        self.assertEqual(["enrichment-upload/enrichment-us.tar.zst", "enrichment-upload/enrichment-us-9.tar.zst"], uploads[0][3:5])

    def test_no_archive_is_nothing_to_publish(self) -> None:
        step = self.publish(Files.in_memory())
        self.assertEqual(0, step.tree("us", "true", "convergence.log"))
        self.assertIn("nothing to publish — no enrichment-upload/enrichment-us.tar.zst\n", step.out.getvalue())


class PinFilesTest(unittest.TestCase):
    def pin_of(self, files: Files, runner: ScriptedRunner) -> pin.Pin:
        step = convergence_publish.Publish({"FIXTURE_RELEASE_TAG": "t"}, runner, io.StringIO(), CLOCK, files)
        return pin.Pin(step, "9", "success", "diag", now=lambda: 0.0)

    def test_the_served_findings_are_found_under_the_diagnostics_directory_and_a_missing_one_has_none(self) -> None:
        files = Files.in_memory()
        files.write_text("diag/x/us-served-served.txt", "")
        files.write_text("diag/us-other.txt", "")
        files.write_text("diag/pl-served-a.txt", "")
        guard = self.pin_of(files, ScriptedRunner())
        self.assertEqual([files.path("diag/x/us-served-served.txt")], guard.findings_files("us"))
        self.assertEqual([], pin.Pin(guard.publish, "9", "success", "none", now=lambda: 0.0).findings_files("us"))

    def test_the_corpus_is_staged_under_its_archive_name_and_uploaded_then_the_stage_is_gone(self) -> None:
        files = Files.in_memory()
        files.write_bytes("corpus/scrapes-us.tar.gz", b"corpus")
        runner = ScriptedRunner()
        guard = self.pin_of(files, runner)
        self.assertTrue(guard.archived("us", "corpus/scrapes-us.tar.gz"))
        upload = next(c for c in runner.seen if "upload" in c)
        self.assertEqual(("scrapes-us-9.tar.gz", "identity-recordings"), (os.path.basename(upload[3]), upload[2]))
        self.assertFalse(files.exists(os.path.dirname(upload[3])))

    def test_a_corpus_that_is_not_there_is_not_archived(self) -> None:
        self.assertFalse(self.pin_of(Files.in_memory(), ScriptedRunner()).archived("us", "corpus/none.tar.gz"))

    def test_put_writes_the_asset_in_the_working_directory_before_it_uploads(self) -> None:
        files = Files.in_memory()
        self.pin_of(files, ScriptedRunner()).put("pin-moves.tsv", "row\n")
        self.assertEqual("row\n", files.read_text("pin-moves.tsv"))


class SetupFilesTest(unittest.TestCase):
    def setup_of(self, files: Files, runner: Optional[ScriptedRunner] = None, env: Optional[dict[str, str]] = None) -> convergence_setup.Setup:
        return convergence_setup.Setup({"FIXTURE_RELEASE_TAG": "t", **(env or {})}, runner or ScriptedRunner(), io.StringIO(), CLOCK, files)

    def test_the_staged_tree_is_moved_in_entry_by_entry_and_a_present_directory_is_merged_by_cp(self) -> None:
        files = Files.in_memory()
        files.write_text("stage/enrichment-us/a.html", "a")
        files.write_text("stage/corpus/b.html", "b")
        files.write_text("test/resources/fixtures/corpus/old.html", "old")
        runner = ScriptedRunner()
        convergence_setup_unpack.move_tree_in(self.setup_of(files, runner), "stage")
        self.assertEqual("a", files.read_text("test/resources/fixtures/enrichment-us/a.html"))
        self.assertFalse(files.exists("stage/enrichment-us"))
        self.assertEqual([["cp", "-a", "stage/corpus/.", "test/resources/fixtures/corpus/"]], runner.seen)

    def test_no_stage_moves_nothing_but_the_fixtures_directory_is_there(self) -> None:
        files = Files.in_memory()
        convergence_setup_unpack.move_tree_in(self.setup_of(files), "no-stage")
        self.assertTrue(files.is_dir("test/resources/fixtures"))

    def test_regular_files_counts_files_below_the_roots_never_links_and_a_missing_root_is_none(self) -> None:
        files = Files.in_memory()
        files.write_text("a/x.txt", "")
        files.write_text("a/deep/y.txt", "")
        files.write_text("b/link.txt", "")
        assert isinstance(files.disk, InMemoryDisk)
        files.disk.links.add(files.path("b/link.txt"))
        self.assertEqual(2, convergence_release.regular_files(files, "a", "b", "missing"))

    def test_named_counts_the_files_ending_in_the_suffix_and_a_missing_root_is_none(self) -> None:
        files = Files.in_memory()
        files.write_text("cache/one.entry", "")
        files.write_text("cache/deep/two.entry", "")
        files.write_text("cache/other.txt", "")
        self.assertEqual((2, 0), (convergence_setup_unpack.named(files, "cache", ".entry"),
                                  convergence_setup_unpack.named(files, "missing", ".entry")))

    def test_the_archive_release_corpus_replaces_scrapes_code_tar_gz_and_its_stage_goes(self) -> None:
        files = Files.in_memory()

        class Present(convergence_release.GitHub):
            def optional(self, *args: str, release_exists: bool = False, timeout: Optional[str] = None,
                         bound: Optional[float] = None) -> bool:
                files.write_text("scrape-archive/from-archive/scrapes-us-9.tar.zst", "z")
                return True

        step = self.setup_of(files)
        step.github = Present(step.runner, step.env, files)
        self.assertTrue(convergence_setup_unpack.Corpus(step).from_archive("us", "9"))
        self.assertEqual("z", files.read_text("scrape-archive/scrapes-us.tar.gz"))
        self.assertFalse(files.exists("scrape-archive/from-archive"))

    def test_the_recorded_pair_is_the_first_line_of_the_marker_and_pins_keep_each_pair(self) -> None:
        files = Files.in_memory()

        class Marker(convergence_release.GitHub):
            def optional(self, *args: str, release_exists: bool = False, timeout: Optional[str] = None,
                         bound: Optional[float] = None) -> bool:
                files.write_text(os.path.join(args[args.index("--dir") + 1], args[args.index("--pattern") + 1]), "9 T tree\nsecond\n")
                return True

        step = self.setup_of(files)
        step.github = Marker(step.runner, step.env, files)
        self.assertEqual((0, "9 T tree"), step.read_pin("us"))


class RestoreFilesTest(unittest.TestCase):
    def test_a_gzip_working_tree_beside_a_zstd_one_is_dropped_and_the_first_archive_is_unpacked(self) -> None:
        files = Files.in_memory()
        files.write_text("stage.archive/enrichment-us.tar.gz", "")
        files.write_text("stage.archive/enrichment-us.tar.zst", "")
        runner = ScriptedRunner()
        self.assertEqual(0, restore_enrichment_tree.Restore("us", "record", "stage", {"FIXTURE_RELEASE_TAG": "t"}, runner,
                                                            files).run("t"))
        self.assertEqual(["enrichment-us.tar.zst"], files.list("stage.archive"))
        self.assertTrue(files.is_dir("stage"))
        self.assertTrue(any(c[-2:] == ["stage.archive/enrichment-us.tar.zst", "stage"] for c in runner.seen))


if __name__ == "__main__":
    unittest.main()
