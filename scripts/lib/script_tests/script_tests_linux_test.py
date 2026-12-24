"""What run-script-tests --linux decides from what it read (script_tests_linux): the object directories an alternates
file names, the mounts of the git metadata, whether a failed build retries from Docker Hub and with which recipe --
no Docker, no git. The black-box cases (scripts/run_script_tests_linux_test.py) run the container through a stub.
Run: python3 scripts/lib/script_tests/script_tests_linux_test.py"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.script_tests_linux import (Container, alternate_object_dirs, alternate_targets, answer,  # noqa: E402
                                             from_hub, git_mounts, metadata_entries, metadata_tar,
                                             mirror_lost, passwd_mount, Slot)
from seams.tool_files import Files  # noqa: E402
from script_tests.script_tests_linux import first_held, first_runnable  # noqa: E402
from script_tests.tree_slots import chosen_base, idle_slots, retired_bases  # noqa: E402


class TreeSlotsTest(unittest.TestCase):
    def test_the_base_is_the_override_then_the_mounted_volume_then_the_home(self) -> None:
        home, vol = "/h", {"RUN_SCRIPT_TESTS_LINUX_VOLUME": "/v"}
        self.assertEqual("/o", chosen_base({"RUN_SCRIPT_TESTS_LINUX_TREE": "/o", **vol}, home, True))
        self.assertEqual("/v/movies-linux-tree", chosen_base(vol, home, True))
        self.assertEqual("/Volumes/kinowo-cache/movies-linux-tree", chosen_base({}, home, True))
        self.assertEqual("/h/.cache/movies-linux-tree", chosen_base(vol, home, False))
        self.assertEqual(["/h/.cache/movies-linux-tree"], retired_bases("/v/movies-linux-tree", home))
        self.assertEqual([], retired_bases("/h/.cache/movies-linux-tree", home))

    def test_only_a_slot_idle_two_days_goes_the_oldest_first(self) -> None:
        day = 24 * 3600
        used = {"a": 100 * day, "b": 98 * day, "c": 97 * day - 1, "d": 90 * day}
        self.assertEqual(["d", "c", "b"], idle_slots(used, 100 * day))
        self.assertEqual([], idle_slots({"a": 99 * day + 1}, 100 * day))


class SlotLockTest(unittest.TestCase):
    """The slot's flock is a kernel lock, so the real filesystem is the behaviour: a held slot is skipped, a freed one taken."""

    def slot(self, base: str) -> Slot:
        container = Container("/c", "r", "/l", (), "/h", "/sync", "/s", tree_base=base)

        class Synced(Slot):
            def synced(self, tree: str) -> bool:
                return True

        return Synced(container, print, lambda _s: None, Files.here())

    def test_a_slot_another_run_holds_is_skipped_and_one_given_up_is_taken_again(self) -> None:
        with tempfile.TemporaryDirectory() as base:
            first, second = self.slot(base), self.slot(base)
            self.assertEqual(os.path.join(base, "slot-0"), first.try_slot(base, 0))
            self.assertIsNone(second.try_slot(base, 0))
            self.assertEqual(os.path.join(base, "slot-1"), second.try_slot(base, 1))
            assert first.held is not None
            first.held.give()
            self.assertEqual(os.path.join(base, "slot-0"), self.slot(base).try_slot(base, 0))


class AlternatesTest(unittest.TestCase):
    def test_comments_and_blank_lines_are_skipped_and_a_relative_one_is_under_the_objects(self) -> None:
        self.assertEqual(["/other/objects", "/repo/objects/../../shared/objects"],
                         alternate_targets("# a comment\n/other/objects\n\n../../shared/objects\n", "/repo/objects"))


class OnTheDiskTest(unittest.TestCase):
    """The files the container run reads and writes, over the in-memory disk."""

    def setUp(self) -> None:
        self.files = Files.in_memory()

    def test_alternates_are_followed_transitively_and_only_the_directories_that_exist_count(self) -> None:
        self.files.write_text("/o/objects/info/alternates", "/o/a\n/o/missing\n")
        self.files.write_text("/o/a/info/alternates", "/o/b\n")
        self.files.write_text("/o/b/x", "")
        self.assertEqual(["/o/a", "/o/b"], alternate_object_dirs("/o/objects", self.files))
        self.assertEqual([], alternate_object_dirs("/none", self.files))

    def test_the_metadata_entries_are_those_the_checkout_has_the_worktrees_own_under_its_prefix(self) -> None:
        self.files.write_text("/r/.git/HEAD", "")
        self.files.write_text("/r/.git/config", "")
        self.files.write_text("/r/.git/worktrees/w/HEAD", "")
        self.assertEqual(["HEAD", "config"], sorted(metadata_entries("/r/.git", "/r/.git", self.files)))
        self.assertEqual(["HEAD", "config", "worktrees/w/HEAD"],
                         sorted(metadata_entries("/r/.git", "/r/.git/worktrees/w", self.files)))

    def container(self) -> Container:
        return Container("/r", "FROM x", "/logs", ["inner"], "/h", "sync", "/scratch", tree_base="/base")

    def test_the_passwd_file_names_root_and_this_user_and_is_mounted_read_only(self) -> None:
        mount = passwd_mount(self.container(), self.files)
        path = mount[1].split(":")[0]
        self.assertEqual((["-v"], True), (mount[:1], self.files.read_text(path).startswith("root:x:0:0:")))
        self.assertTrue(mount[1].endswith(":/etc/passwd:ro"))


class MountsTest(unittest.TestCase):
    def test_the_metadata_is_a_tmpfs_and_the_objects_and_their_alternates_read_only(self) -> None:
        self.assertEqual(["--mount", "type=tmpfs,destination=/r/.git,tmpfs-mode=1777",
                          "-v", "/r/.git/objects:/r/.git/objects:ro", "-v", "/alt:/alt:ro"],
                         git_mounts("/r/.git", ["/alt"]))
        self.assertEqual([], git_mounts("", ["/alt"]))

    def test_no_git_dir_streams_nothing(self) -> None:
        self.assertEqual(["true"], metadata_tar("", "", Files.in_memory()))

    def test_a_failed_command_answers_nothing(self) -> None:
        self.assertEqual(("/r/.git", ""), (answer((0, "/r/.git\n")), answer((128, "fatal\n"))))


class BuildTest(unittest.TestCase):
    def test_only_a_lost_mirror_blob_retries_from_docker_hub(self) -> None:
        self.assertTrue(mirror_lost("ERROR: failed: unknown blob"))
        self.assertFalse(mirror_lost("ERROR: no space left on device"))

    def test_the_hub_recipe_swaps_only_the_first_mirror_base(self) -> None:
        recipe = "FROM mirror.gcr.io/library/ubuntu:24.04\nRUN echo FROM mirror.gcr.io/library/x\n"
        self.assertEqual("FROM docker.io/library/ubuntu:24.04\nRUN echo FROM mirror.gcr.io/library/x\n", from_hub(recipe))


class FirstChoicesTest(unittest.TestCase):
    def test_the_first_held_attempt_is_taken_and_none_is_made_past_it(self) -> None:
        made: list[int] = []

        def attempts():
            for n, tree in enumerate([None, "", "/t"]):
                made.append(n)
                yield tree

        self.assertEqual("", first_held(attempts()))
        self.assertEqual([0, 1], made)
        self.assertIsNone(first_held(iter([None])))

    def test_the_first_runnable_path_is_named_and_none_when_there_is_none(self) -> None:
        self.assertEqual("/b", first_runnable(["/a", "/b", "/c"], [False, True, True]))
        self.assertIsNone(first_runnable(["/a"], [False]))


if __name__ == "__main__":
    unittest.main()
