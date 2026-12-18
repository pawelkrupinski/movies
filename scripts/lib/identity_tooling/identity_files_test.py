"""The identity tools' file reads over an in-memory disk (no real directory): the older-ref export files, the seed
candidates, the verdict record, a capture's directory and judgements, the CI index and a workflow's name."""
from __future__ import annotations

import os
import sys
import time
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from identity_tooling import identity_what_if_record  # noqa: E402
from identity_tooling.base import identity_older_refs  # noqa: E402
from identity_tooling.base.identity_context import Context  # noqa: E402
from identity_tooling.base.identity_lock import Locks  # noqa: E402
from identity_tooling.base.identity_tree_seeds import Seeds, classpath_lock  # noqa: E402
from identity_tooling.cache.identity_captures import JUDGEMENT_FILE, Captures  # noqa: E402
from identity_tooling.ci import identity_dispatch  # noqa: E402
from seams.tool_files import Files  # noqa: E402

CACHE = "/cache"
REPO = "/repo"
KEPT = os.path.join("target", "identity-tools", "classpath")


def context(files: Files) -> Context:
    return Context({"KINOWO_IDENTITY_CACHE": CACHE}, REPO, files)


class OlderRefsTest(unittest.TestCase):
    def test_a_declaration_with_windows_line_ends_is_exported_and_a_hidden_source_is_not(self) -> None:
        files = Files.in_memory()
        main = "/tree/common/src/main/scala/services"
        files.write_text(f"{main}/movies/TitleNormalizer.scala", "package services.movies\r\nfinal class TitleNormalizer\r\n")
        files.write_text(f"{main}/billing/Parse.scala", "object Parse\n")
        files.write_text(f"{main}/billing/.Hidden.scala", "object Hidden\n")
        identity_older_refs.older_titles(files, "/tree")
        written = files.read_text(f"{main}/titles/OlderRefTitles.scala")
        self.assertIn("export services.movies.TitleNormalizer\n", written)
        self.assertIn("  export services.billing.Parse\n", written)
        self.assertNotIn("Hidden", written)


class SeedsTest(unittest.TestCase):
    def test_candidates_are_the_checkout_then_the_kept_trees_newest_first_without_hidden_refs(self) -> None:
        clock = [0.0]
        files = Files.in_memory(now=lambda: clock[0])
        files.make_directories(f"{REPO}/worker/target")
        for stamp, ref in enumerate(["old", "new", ".hidden"], start=1):
            clock[0] = float(stamp)
            files.write_text(f"{CACHE}/refs/{ref}/{KEPT}", "cp\n")
        files.make_directories(f"{CACHE}/refs/bare")  # a ref with nothing kept
        found = Seeds(context(files)).candidates()
        self.assertEqual([REPO, f"{CACHE}/refs/new", f"{CACHE}/refs/old"], found)

    def test_no_refs_directory_is_no_candidate(self) -> None:
        self.assertEqual([], Seeds(context(Files.in_memory())).candidates())

    def test_a_tree_is_compiling_only_by_a_lock_that_holds_a_pid(self) -> None:
        files = Files.in_memory()
        seeds = Seeds(context(files))
        self.assertFalse(seeds.compiling("/tree"))
        files.write_text(f"{CACHE}/locks/{classpath_lock('/tree')}.flock", "")
        self.assertFalse(seeds.compiling("/tree"))


class VerdictRecordTest(unittest.TestCase):
    def test_a_verdict_is_appended_and_the_newest_of_each_country_read_back(self) -> None:
        files = Files.in_memory()
        identity_what_if_record.record_verdict(files, CACHE, "h", "b", "pl", "moved", "diff", now=0.0)
        identity_what_if_record.record_verdict(files, CACHE, "h", "b", "de", "done", "-", now=0.0)
        identity_what_if_record.record_verdict(files, CACHE, "h", "b", "pl", "done", "-", now=0.0)
        self.assertEqual("pl done, de done", identity_what_if_record.verdicts(files, CACHE, "h", "b"))
        recorded = files.read_text(identity_what_if_record.verdicts_file(CACHE, "h", "b")).splitlines()
        self.assertEqual(3, len(recorded))
        self.assertEqual("1970-01-01T00:00:00Z", recorded[0].split("\t")[2])
        self.assertIsNone(identity_what_if_record.verdicts(files, CACHE, "x", "y"))


class CapturesTest(unittest.TestCase):
    def captures(self, files: Files) -> Captures:
        ctx = context(files)
        return Captures(ctx, Locks(ctx))

    def test_a_directory_is_the_capture_and_its_own_judgements_win_over_the_checkouts(self) -> None:
        files = Files.in_memory()
        files.write_text("/cap/pl.json.gz", "x")
        captures = self.captures(files)
        self.assertEqual("/cap", captures.capture("/cap", ["pl"]))
        self.assertTrue(captures.judgements("/cap").startswith(REPO))
        files.write_text(f"/cap/{JUDGEMENT_FILE}", "j")
        self.assertEqual(f"/cap/{JUDGEMENT_FILE}", captures.judgements("/cap"))

    def test_the_checkouts_judgements_are_copied_whole_or_refused_when_missing(self) -> None:
        files = Files.in_memory()
        captures = self.captures(files)
        out = _Sink()
        self.assertFalse(captures.copy_of_checkouts_judgements(out))  # type: ignore[arg-type]
        files.write_bytes(f"{REPO}/test/resources/fixtures/identity-judgements.tsv", b"a\tb\n")
        self.assertTrue(captures.copy_of_checkouts_judgements(out))  # type: ignore[arg-type]
        self.assertEqual(b"a\tb\n", out.data)


class _Sink:
    def __init__(self) -> None:
        self.data = b""

    def write(self, data: bytes) -> int:
        self.data += data
        return len(data)


class IndexRunner:
    """Every git call answers 0; records the index file a call is given and whether it existed."""

    def __init__(self, files: Files) -> None:
        self.files = files
        self.indexes: List[str] = []
        self.empty: List[bool] = []

    def run(self, command: tool_process.Command) -> int:
        return 0

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        index = command.env["GIT_INDEX_FILE"]
        self.indexes.append(index)
        self.empty.append(self.files.read_text(index) == "")
        return tool_process.Captured(0, "abc123\n", "")


class MeasureCiTest(unittest.TestCase):
    def test_main_ci_over_lays_main_over_an_empty_index_that_is_gone_afterwards(self) -> None:
        files = Files.in_memory()
        runner = IndexRunner(files)
        ci = identity_dispatch.MeasureCi(runner, {}, tool_git.Git(runner, {}, REPO), None, files)  # type: ignore[arg-type]
        self.assertEqual("abc123", ci.main_ci_over("origin", "0123456789", "measure"))
        self.assertEqual(6, len(runner.indexes))
        self.assertEqual(1, len(set(runner.indexes)))
        self.assertTrue(all(runner.empty))
        self.assertFalse(files.exists(runner.indexes[0]))

    def test_a_workflow_is_named_by_its_first_name_line_with_any_line_ends(self) -> None:
        files = Files.in_memory()
        files.write_text("/w/a.yml", "on: push\r\nname:  Main run \r\njobs:\r\n")
        files.write_text("/w/b.yml", "on: push\n")
        self.assertEqual("Main run", identity_dispatch.workflow_name(files, "/w/a.yml"))
        self.assertEqual("", identity_dispatch.workflow_name(files, "/w/b.yml"))
        self.assertEqual("", identity_dispatch.workflow_name(files, "/w/missing.yml"))


if __name__ == "__main__":
    unittest.main()
