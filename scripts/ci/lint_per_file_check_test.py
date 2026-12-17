#!/usr/bin/env python3
"""lint_per_file_check.py: a lint judging each file alone is PER-FILE however a file is changed, twinned or emptied; one
reading across files -- a name registered twice, an index naming the scripts that must exist -- is CROSS-FILE, and so
is one failing with no file named; every file it changed is put back. LINT_PER_FILE_CHECK_UNDER_TEST names another
copy of the tool."""

import importlib.util
import os
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
from harness.cli_harness import ScratchRepositoryCase, scratch_git  # noqa: E402
TOOL = os.environ.get("LINT_PER_FILE_CHECK_UNDER_TEST") or os.path.join(HERE, "lint_per_file_check.py")
spec = importlib.util.spec_from_file_location("lint_per_file_check", TOOL)
T = importlib.util.module_from_spec(spec)
spec.loader.exec_module(T)

FILES = {f"scripts/tool{i}.sh": f"echo tool{i}\n" for i in range(6)}
FILES.update({"scripts/index.txt": "tool0.sh\ntool1.sh\ntool2.sh\ntool3.sh\ntool4.sh\ntool5.sh\n"})
# each script alone: no line says `sleep`
PER_FILE = 'for f in scripts/*.sh; do grep -l sleep "$f"; done | grep . && exit 1; exit 0'
# no two scripts echo the same thing
UNIQUE = 'cat scripts/*.sh | sort | uniq -d | grep . && { ls scripts/*.sh; exit 1; }; exit 0'
# every script the index names exists and is non-empty
INDEX = 'while read -r s; do [ -s "scripts/$s" ] || { echo "scripts/$s is missing"; exit 1; }; done < scripts/index.txt; ls scripts > /dev/null'
SILENT = 'ls scripts > /dev/null; cat scripts/*.sh > /dev/null; [ "$(cat scripts/*.sh | wc -l)" -ge 6 ]'


# the check sees reads by atime (lint_reads_trace.atime_moves): where they do not move it refuses, and these skip
FILE_READS, DIRECTORY_LISTINGS = T.trace.atime_moves(tempfile.gettempdir())


@unittest.skipUnless(FILE_READS and DIRECTORY_LISTINGS,
                     "atimes do not move on this filesystem (noatime / a bind mount): the check refuses to run here")
class LintPerFileCheckTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.commit(FILES, "base")
        self.cwd = os.getcwd()
        os.chdir(self.repo)

    def tearDown(self):
        os.chdir(self.cwd)

    def verdict(self, script):
        files, dirs = T.trace.tracked()
        return T.check_command(["sh", "-c", script], None, files + dirs, {}, 3)[0]

    def test_a_lint_judging_each_file_alone_is_per_file_and_every_file_is_put_back(self):
        self.assertEqual(self.verdict(PER_FILE), "PER-FILE")
        status = scratch_git(self.repo, "status", "--porcelain")
        self.assertEqual(status, "", "every changed file put back, every twin removed")

    def test_a_lint_comparing_files_is_cross_file(self):
        self.assertEqual(self.verdict(UNIQUE), "CROSS-FILE")

    def test_a_lint_whose_index_names_other_files_is_cross_file(self):
        self.assertEqual(self.verdict(INDEX), "CROSS-FILE")

    def test_a_lint_failing_with_no_file_named_is_cross_file(self):
        self.assertEqual(self.verdict(SILENT), "CROSS-FILE")


class SplitReadsTest(unittest.TestCase):
    def test_files_sorted_and_directories_without_their_trailing_slash(self):
        kinds = [("b", True, False), ("d/", False, True), ("a", True, False), ("gone", False, False)]
        self.assertEqual(T.split_reads(kinds), (["a", "b"], {"d"}))


class BytesHost:
    """The part of lint_reads_trace.Host `mutated` uses, over a dict of path -> bytes."""

    def __init__(self, files):
        self.files = dict(files)

    def read_bytes(self, path):
        return self.files[path]

    def write_bytes(self, path, data):
        self.files[path] = data

    def remove_if_present(self, path):
        self.files.pop(path, None)


class MutationDecisions(unittest.TestCase):
    def test_texts_are_written_created_files_added_and_everything_put_back_even_when_the_action_raises(self):
        host = BytesHost({"a": b"A", "b": b"B"})
        seen = []

        def action():
            seen.append(dict(host.files))
            raise RuntimeError("boom")
        with self.assertRaises(RuntimeError):
            T.mutated({"a": b"", "b": b"A"}, {"new": b"N"}, action, host)
        self.assertEqual([{"a": b"", "b": b"A", "new": b"N"}], seen)
        self.assertEqual({"a": b"A", "b": b"B"}, host.files)

    def test_the_actions_answer_is_returned(self):
        self.assertEqual(7, T.mutated({}, {}, lambda: 7, BytesHost({})))

if __name__ == "__main__":
    unittest.main()
