#!/usr/bin/env python3
"""scripts/identity-recordings prune over a real cache directory and git repository, GitHub answered by InMemoryGh: a
cited recording the archive lacks is uploaded, verified and only then removed; an uncited one removed, a pin kept;
--dry-run changes nothing; an unread pin removes nothing; a download's lock keeps its directory; a damaged tarball is
never uploaded and keeps its recording."""
from __future__ import annotations

import gzip
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
from typing import Dict, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
import identity_recordings_cli as cli  # noqa: E402
from harness import cli_harness  # noqa: E402
import tool_process  # noqa: E402
from identity_tooling.cache.recording_prune import COUNTRIES, DAY  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402
from vcs import tool_github  # noqa: E402

NOW = 2_000_000_000.0
FIXTURES = os.path.join("pair", "test", "resources", "fixtures")


def releases(pin: str = "900") -> Dict[str, Dict[str, bytes]]:
    texts = {f"hermetic-{cc}.txt": f"{pin} 2026-12-21T00:00:00Z enrichment-{cc}-{pin}.tar.zst\n".encode() for cc in COUNTRIES}
    texts.update({f"prod-latest-{cc}.txt": b"950 2026-12-23T00:00:00Z x\n" for cc in COUNTRIES})
    texts["pin-moves.tsv"] = b"2026-12-05T15:51:02Z\tpl\t573\t900\n"
    return {cli.RELEASE: texts, cli.ARCHIVE: {"scrapes-pl-501.tar.gz": b"held"}}


class PruneTest(unittest.TestCase):
    def setUp(self) -> None:
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root, self.repo = os.path.join(work.name, "cache"), os.path.join(work.name, "repo")
        cli_harness.scratch_repo(self.repo)
        with open(os.path.join(self.repo, "notes.md"), "w") as f:
            f.write("the recording of run 501 showed it; 5011 is another\n")
        cli_harness.scratch_git(self.repo, "add", "notes.md")
        self.gh = tool_github.InMemoryGh(releases=releases())
        self.table = InMemoryLockTable()
        for run in ("900", "501", "502"):
            self.recording(run)

    def recording(self, run: str, days: float = 30) -> None:
        """A pl recording laid out as a download leaves it, last written `days` ago."""
        directory = os.path.join(self.root, "recordings", run)
        corpus, tree = os.path.join(directory, FIXTURES, "corpus"), os.path.join(directory, FIXTURES, "enrichment-pl")
        scrape = os.path.join(directory, "archive", "scrape-pl")
        for path in (corpus, tree, scrape):
            os.makedirs(path)
        with open(os.path.join(corpus, "cinema-scrapes-pl.json.gz"), "wb") as f:
            f.write(gzip.compress(b"[]"))
        with open(os.path.join(directory, "archive", f"enrichment-pl-{run}.tar.gz"), "wb") as f:
            f.write(gzip.compress(f"tree {run}".encode()))
        with open(os.path.join(scrape, "scrapes-pl.tar.gz"), "wb") as f:
            f.write(gzip.compress(f"corpus {run}".encode()))
        for path in (directory, os.path.join(directory, "archive"), os.path.join(directory, "pair")):
            os.utime(path, (NOW - days * DAY, NOW - days * DAY))

    def prune(self, *args: str) -> Tuple[int, str, str]:
        files = Files.here()
        cache = cli.Cache(files, Locks(self.table), self.root)
        env = dict(cli_harness.isolated_env(os.environ))
        runner = tool_process.SubprocessRunner()
        prune = cli.Prune(cache, cli.Releases(tool_github.GitHub(self.gh, env, files), files),
                          cli.Shell(runner, env, self.repo), ManualClock(wall=NOW))
        out, err = StringIO(), StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = prune.run(cli.options(["prune", *args]) or cli.Options(False, 60))
        return code, out.getvalue(), err.getvalue()

    def laid(self, run: str) -> bool:
        return os.path.isdir(os.path.join(self.root, "recordings", run))

    def test_a_cited_recording_is_archived_and_verified_before_it_goes_an_uncited_one_just_goes(self) -> None:
        code, out, err = self.prune()
        self.assertEqual(0, code, err)
        self.assertEqual(gzip.compress(b"tree 501"), self.gh.releases[cli.ARCHIVE]["enrichment-pl-501.tar.gz"])
        self.assertEqual(b"held", self.gh.releases[cli.ARCHIVE]["scrapes-pl-501.tar.gz"])  # never replaced
        self.assertNotIn("enrichment-pl-502.tar.gz", self.gh.releases[cli.ARCHIVE])
        self.assertEqual((True, False, False), (self.laid("900"), self.laid("501"), self.laid("502")))
        self.assertRegex(out, r"^identity-recordings prune: freed \d+\.\d GB in 2 directories \(1 archived first\); kept 1")
        self.assertFalse(os.listdir(os.path.join(self.root, "tmp-archive")))  # the staged links went

    def test_a_pass_sweeps_what_one_cut_short_left_behind(self) -> None:
        for leftover in ("recordings-pruning/499/pair", "tmp-archive"):
            os.makedirs(os.path.join(self.root, leftover))
        with open(os.path.join(self.root, "tmp-archive", "enrichment-pl-499.tar.gz"), "wb") as f:
            f.write(b"staged")
        self.assertEqual(0, self.prune()[0])
        self.assertEqual([], os.listdir(os.path.join(self.root, "recordings-pruning")))
        self.assertFalse(os.path.exists(os.path.join(self.root, "tmp-archive", "enrichment-pl-499.tar.gz")))

    def test_a_dry_run_changes_nothing(self) -> None:
        code, out, err = self.prune("--dry-run")
        self.assertEqual(0, code, err)
        self.assertIn("would free", out)
        self.assertEqual((True, True, True), (self.laid("900"), self.laid("501"), self.laid("502")))
        self.assertNotIn("enrichment-pl-501.tar.gz", self.gh.releases[cli.ARCHIVE])

    def test_an_unread_pin_removes_nothing(self) -> None:
        del self.gh.releases[cli.RELEASE]["hermetic-es.txt"]
        code, _, err = self.prune()
        self.assertEqual(1, code)
        self.assertIn("inputs unread", err)
        self.assertEqual((True, True, True), (self.laid("900"), self.laid("501"), self.laid("502")))

    def test_a_directory_a_download_holds_is_kept(self) -> None:
        Locks(self.table).take("recording-502-uk")
        code, _, err = self.prune()
        self.assertEqual(0, code, err)
        self.assertTrue(self.laid("502"))
        self.assertIn("skip\t502", err)

    def test_a_damaged_tarball_is_never_uploaded_and_keeps_its_recording(self) -> None:
        with open(os.path.join(self.root, "recordings", "501", "archive", "enrichment-pl-501.tar.gz"), "wb") as f:
            f.write(gzip.compress(b"tree 501")[:-4])
        code, _, err = self.prune()
        self.assertEqual(1, code)
        self.assertNotIn("enrichment-pl-501.tar.gz", self.gh.releases[cli.ARCHIVE])
        self.assertTrue(self.laid("501"))
        self.assertIn("NOT uploaded", err)

    def test_usage(self) -> None:
        self.assertIsNone(cli.options(["prune", "--budget"]))
        self.assertIsNone(cli.options(["sweep"]))
        self.assertEqual(cli.Options(True, 30), cli.options(["prune", "--dry-run", "--budget", "30"]))


if __name__ == "__main__":
    unittest.main()
