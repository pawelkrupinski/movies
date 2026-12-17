#!/usr/bin/env python3
"""gh_download.py's public-asset fetch: two fetches of one asset at once (two specs of one test run reading the same
pinned corpus) each land it whole, neither losing its temporary file to the other's rename."""
from __future__ import annotations

import os
import stat
import sys
import tempfile
import threading
import unittest
from typing import List, MutableMapping, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from seams.tool_files import Files  # noqa: E402
from vcs import gh_download  # noqa: E402

# A curl that writes its -o file, holds the transfer open a moment so two fetches overlap, and answers 200.
SLOW_CURL = """#!/bin/sh
out=""
while [ $# -gt 0 ]; do
  if [ "$1" = "-o" ]; then out="$2"; shift; fi
  shift
done
printf 'asset' > "$out"
sleep 0.5
printf 200
"""


class ConcurrentFetchTest(unittest.TestCase):
    def test_two_fetches_of_one_asset_at_once_both_land_it(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            curl = os.path.join(tmp, "curl")
            with open(curl, "w") as f:
                f.write(SLOW_CURL)
            os.chmod(curl, os.stat(curl).st_mode | stat.S_IEXEC)
            env = {**os.environ, "KINOWO_CURL": curl}
            dest = os.path.join(tmp, "archive", "scrapes-pl-573.tar.gz")
            results: List[object] = []

            def fetch() -> None:
                try:
                    results.append(gh_download.public_into(gh_download.Io(Files.here()), env, 30, "https://example.invalid/a", dest, "a"))
                except OSError as error:  # the shared temporary file renamed away by the other fetch
                    results.append(error)

            threads = [threading.Thread(target=fetch) for _ in range(2)]
            for thread in threads:
                thread.start()
            for thread in threads:
                thread.join()
            self.assertEqual(results, [gh_download.OK, gh_download.OK])
            with open(dest) as f:
                self.assertEqual(f.read(), "asset")
            self.assertEqual(sorted(os.listdir(os.path.dirname(dest))), ["scrapes-pl-573.tar.gz"])


class PureDecisionsTest(unittest.TestCase):
    def test_the_wait_for_a_spent_limit_is_its_reset_plus_slack_and_jitter_or_none(self) -> None:
        wait = gh_download.reset_wait
        self.assertEqual(105, wait(0, "1100\n", 1000, 600, 5, 0))
        self.assertEqual(112, wait(0, "1100", 1000, 600, 5, 7))
        self.assertEqual(5, wait(0, "900", 1000, 600, 5, 0))  # a reset already past: the slack alone
        self.assertIsNone(wait(0, "2000", 1000, 600, 5, 0))  # over max_wait away
        self.assertIsNone(wait(1, "1100", 1000, 600, 5, 0))  # gh failed
        self.assertIsNone(wait(0, "", 1000, 600, 5, 0))  # no limit is spent

    def test_a_download_part_goes_beside_its_destination_or_in_the_system_directory_for_stdout(self) -> None:
        self.assertEqual((None, ""), gh_download.part_place("-"))
        self.assertEqual(("out", "a.tgz."), gh_download.part_place("out/a.tgz"))
        self.assertEqual((".", "a.tgz."), gh_download.part_place("a.tgz"))

    def test_only_a_run_download_has_a_directory_to_empty_and_it_is_the_last_one_given(self) -> None:
        dirs = gh_download.run_download_dirs
        self.assertEqual(["b"], dirs(["run", "download", "1", "--dir", "a", "--dir", "b"]))
        self.assertEqual([], dirs(["release", "download", "t", "--dir", "a"]))
        self.assertEqual([], dirs(["run", "download", "1"]))

    def test_a_run_downloads_directory_is_emptied_files_directories_and_links_alike_and_a_missing_one_is_fine(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = os.path.join(tmp, "keep")
            os.makedirs(target)
            directory = os.path.join(tmp, "dl")
            os.makedirs(os.path.join(directory, "sub"))
            open(os.path.join(directory, "sub", "f"), "w").close()
            open(os.path.join(directory, "a"), "w").close()
            os.symlink(target, os.path.join(directory, "link"))
            io = gh_download.Io(Files.here())
            gh_download.emptied(io, ["run", "download", "1", "--dir", directory])
            gh_download.emptied(io, ["run", "download", "1", "--dir", os.path.join(tmp, "missing")])
            self.assertEqual([], os.listdir(directory))
            self.assertTrue(os.path.isdir(target))


class InMemoryIoTest(unittest.TestCase):
    """The leaf's file operations over the in-memory disk: no real file is touched."""

    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.io = gh_download.Io(self.files)

    def test_a_part_is_made_beside_its_destination_and_lands_over_it_leaving_no_part(self) -> None:
        self.files.write_text("out/a.tgz", "old")
        part = gh_download.part_of(self.io, "out/a.tgz")
        assert part is not None
        self.files.write_text(part, "new")
        self.io.land(part, "out/a.tgz")
        self.assertEqual(("new", ["a.tgz"]), (self.files.read_text("out/a.tgz"), self.files.list("out")))

    def test_a_destination_that_exists_is_seen_and_a_missing_one_is_not(self) -> None:
        self.files.write_text("a", "x")
        self.assertEqual((True, False), (self.io.lexists("a"), self.io.lexists("b")))

    def test_the_first_word_of_a_scratch_file_is_read_and_its_scratch_removed(self) -> None:
        scratch = self.io.make_scratch()
        self.files.write_text(f"{scratch}/prod-latest-pl.txt", "123 extra\nmore\n")
        self.assertEqual("123", self.io.first_word(scratch, "prod-latest-pl.txt"))
        self.io.remove_tree(scratch)
        self.assertFalse(self.files.exists(scratch))

    def test_a_run_downloads_directory_is_emptied_of_files_and_directories(self) -> None:
        self.files.write_text("dl/a", "x")
        self.files.write_text("dl/sub/f", "x")
        gh_download.emptied(self.io, ["run", "download", "1", "--dir", "dl"])
        gh_download.emptied(self.io, ["run", "download", "1", "--dir", "missing"])
        self.assertEqual([], self.files.list("dl"))


class FakeIo(gh_download.Io):
    """The download's effects in memory: gh answers from a script, the clock only counts, nothing touches a disk."""

    def __init__(self, answers: List[Tuple[int, str]], limit: Tuple[int, str] = (1, "")) -> None:
        super().__init__(Files.in_memory())
        self.answers, self.limit = list(answers), limit
        self.asked: List[List[str]] = []
        self.slept: List[int] = []
        self.emptied: List[str] = []

    def errors(self, env: MutableMapping[str, str], seconds: int, argv: Sequence[str]) -> Tuple[int, str]:
        self.asked.append(list(argv))
        return self.answers.pop(0)

    def captured(self, env: MutableMapping[str, str], seconds: int, argv: Sequence[str], quiet: bool) -> Tuple[int, str]:
        return self.limit

    def sleep(self, seconds: int) -> None:
        self.slept.append(seconds)

    def wall(self) -> int:
        return 1000

    def jitter(self, ceiling: int) -> int:
        return 0

    def entries(self, directory: str) -> List[str]:
        self.emptied.append(directory)
        return []


RUN = ["run", "download", "1", "--dir", "dl"]


class RetryTest(unittest.TestCase):
    """What a download answers, from gh's scripted answers: no process, no clock."""

    def download(self, io: FakeIo, **env: str) -> int:
        return gh_download.download(io, {"GH_DOWNLOAD_PUBLIC": "0", **env}, 10, RUN)

    def test_a_download_that_works_is_asked_once(self) -> None:
        io = FakeIo([(0, "")])
        self.assertEqual(gh_download.OK, self.download(io))
        self.assertEqual((1, []), (len(io.asked), io.slept))

    def test_a_missing_asset_is_absent_at_once_never_asked_again(self) -> None:
        io = FakeIo([(1, "no assets match the file pattern")])
        self.assertEqual(gh_download.ABSENT, self.download(io))
        self.assertEqual(1, len(io.asked))

    def test_a_plain_failure_is_asked_three_times_the_wait_doubling_and_the_directory_emptied_between(self) -> None:
        io = FakeIo([(1, "boom")] * 3)
        self.assertEqual(gh_download.FAILED, self.download(io))
        self.assertEqual(([5, 10], ["dl", "dl"]), (io.slept, io.emptied))

    def test_a_throttled_read_is_asked_ten_times_and_succeeds_when_gh_does(self) -> None:
        io = FakeIo([(1, "HTTP 502")] * 9 + [(0, "")])
        self.assertEqual(gh_download.OK, self.download(io))
        self.assertEqual([5, 10, 20, 40, 80, 120, 120, 120, 120], io.slept)

    def test_a_release_that_must_exist_is_a_throttled_read_not_an_absent_one(self) -> None:
        io = FakeIo([(1, "release not found"), (0, "")])
        self.assertEqual(gh_download.OK, self.download(io, GH_DOWNLOAD_RELEASE_EXISTS="1"))
        self.assertEqual(gh_download.ABSENT, self.download(FakeIo([(1, "release not found")])))

    def test_a_spent_rate_limit_waits_for_its_reset_instead_of_backing_off(self) -> None:
        io = FakeIo([(1, "API rate limit exceeded"), (0, "")], limit=(0, "1100\n"))
        self.assertEqual(gh_download.OK, self.download(io))
        self.assertEqual([105], io.slept)

    def test_a_reset_too_far_away_is_an_ordinary_backoff(self) -> None:
        io = FakeIo([(1, "API rate limit exceeded"), (0, "")], limit=(0, "9999\n"))
        self.assertEqual(gh_download.OK, self.download(io))
        self.assertEqual([5], io.slept)


class ProdLatestTest(unittest.TestCase):
    def test_a_run_id_is_printed_and_anything_else_said_and_failed(self) -> None:
        self.assertEqual(gh_download.FAILED, gh_download.announced("", gh_download.FAILED, "pl", "rel"))
        self.assertEqual(gh_download.FAILED, gh_download.announced("abc", gh_download.OK, "pl", "rel"))
        self.assertEqual(gh_download.OK, gh_download.announced("573", gh_download.OK, "pl", "rel"))


if __name__ == "__main__":
    unittest.main()
