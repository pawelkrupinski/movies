"""What run-script-tests --linux decides from what it read (script_tests_linux): the object directories an alternates
file names, the mounts of the git metadata, whether a failed build retries from Docker Hub and with which recipe --
no Docker, no git. The black-box cases (scripts/run_script_tests_linux_test.py) run the container through a stub.
Run: python3 scripts/lib/script_tests/script_tests_linux_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.script_tests_linux import (alternate_targets, answer, from_hub, git_mounts,  # noqa: E402
                                             metadata_tar, mirror_lost)


class AlternatesTest(unittest.TestCase):
    def test_comments_and_blank_lines_are_skipped_and_a_relative_one_is_under_the_objects(self) -> None:
        self.assertEqual(["/other/objects", "/repo/objects/../../shared/objects"],
                         alternate_targets("# a comment\n/other/objects\n\n../../shared/objects\n", "/repo/objects"))


class MountsTest(unittest.TestCase):
    def test_the_metadata_is_a_tmpfs_and_the_objects_and_their_alternates_read_only(self) -> None:
        self.assertEqual(["--mount", "type=tmpfs,destination=/r/.git,tmpfs-mode=1777",
                          "-v", "/r/.git/objects:/r/.git/objects:ro", "-v", "/alt:/alt:ro"],
                         git_mounts("/r/.git", ["/alt"]))
        self.assertEqual([], git_mounts("", ["/alt"]))

    def test_no_git_dir_streams_nothing(self) -> None:
        self.assertEqual(["true"], metadata_tar("", ""))

    def test_a_failed_command_answers_nothing(self) -> None:
        self.assertEqual(("/r/.git", ""), (answer((0, "/r/.git\n")), answer((128, "fatal\n"))))


class BuildTest(unittest.TestCase):
    def test_only_a_lost_mirror_blob_retries_from_docker_hub(self) -> None:
        self.assertTrue(mirror_lost("ERROR: failed: unknown blob"))
        self.assertFalse(mirror_lost("ERROR: no space left on device"))

    def test_the_hub_recipe_swaps_only_the_first_mirror_base(self) -> None:
        recipe = "FROM mirror.gcr.io/library/ubuntu:24.04\nRUN echo FROM mirror.gcr.io/library/x\n"
        self.assertEqual("FROM docker.io/library/ubuntu:24.04\nRUN echo FROM mirror.gcr.io/library/x\n", from_hub(recipe))


if __name__ == "__main__":
    unittest.main()
