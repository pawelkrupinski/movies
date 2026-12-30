#!/usr/bin/env python3
"""The pure decisions split out of effectful tools (mixed-py batch 28): the three biggest `ps` rows, the tail of a file's
text, a remote's key hashes, the places a scalafix run works in and its clean-checkout refusal, what a thread dump says of
a queued client, the worktree places of a touched tree, and the CI overlay steps both overlay makers share.
Run: python3 scripts/lib/mixed_py_28_test.py"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from typing import Any

LIB = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, LIB)
sys.path.insert(0, os.path.join(LIB, "processes"))
from code_tools import scalafix_tree, touched_tree  # noqa: E402
from governor import jvm_memory  # noqa: E402
from identity_tooling.ci import identity_dispatch, identity_kept_jvms  # noqa: E402
from sbt_warm import sbt_warm_client  # noqa: E402
from seams.tool_files import Files  # noqa: E402


INFRA = os.path.join(os.path.dirname(os.path.dirname(LIB)), "infra")


def loaded(directory: str, name: str) -> Any:
    """An infra tool's module, loaded by its path (its directory is no package)."""
    sys.path.insert(0, directory)
    spec = importlib.util.spec_from_file_location(name, os.path.join(directory, name + ".py"))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module  # @dataclass reads its class's module from sys.modules (Python 3.13+ refuses an unlisted one)
    spec.loader.exec_module(module)
    return module


def push_k8s_secrets() -> Any:
    return loaded(os.path.join(INFRA, "bin"), "push_k8s_secrets")


class BiggestOfTest(unittest.TestCase):
    def test_the_three_biggest_by_resident_memory_named_by_their_command(self) -> None:
        text = "  100 11 /bin/a\n  4194304 22 /usr/bin/big\n  not 33 junk\n  2097152 44 /x/mid\n  9 55\n  300 66 /s\n"
        self.assertEqual("big 4.0 GB (pid 22), mid 2.0 GB (pid 44), s 0.0 GB (pid 66)", jvm_memory.biggest_of(text))


class HoldersTest(unittest.TestCase):
    def test_the_pids_written_in_the_slot_files_in_slot_order_a_missing_or_empty_slot_passed_over(self) -> None:
        files = Files.in_memory()
        files.write_text("/slots/1.flock", "4242\n")
        files.write_text("/slots/3.flock", "")
        files.write_text("/slots/4.flock", "77")
        self.assertEqual(["4242", "77"], jvm_memory.holders(files, "/slots", 4))


class LastLinesTest(unittest.TestCase):
    def test_the_last_n_lines_each_newline_ended_and_the_final_newline_no_empty_line(self) -> None:
        self.assertEqual("b\nc\n", identity_kept_jvms.last_lines("a\nb\nc\n", 2))
        self.assertEqual("b\nc\n", identity_kept_jvms.last_lines("a\nb\nc", 2))
        self.assertEqual("a\n", identity_kept_jvms.last_lines("a\n", 5))


class KeyHashesTest(unittest.TestCase):
    def test_a_failed_read_has_no_hashes_and_a_line_of_one_word_is_passed_over(self) -> None:
        tool = push_k8s_secrets()
        self.assertIsNone(tool.key_hashes(1, "k h\n"))
        self.assertEqual({"k": "h", "j": "i"}, tool.key_hashes(0, "k h\nlonely\nj i extra\n"))


class ScalafixPlacesTest(unittest.TestCase):
    def test_the_environment_wins_over_the_tools_checkout_and_the_homes_cache(self) -> None:
        self.assertEqual(scalafix_tree.Places(scalafix_tree.TOOLS, "/h/.cache/kinowo-scalafix/" +
                                              os.path.basename(scalafix_tree.TOOLS), "/tmp"),
                         scalafix_tree.Places.of({}, "/h"))
        env = {"KINOWO_SCALAFIX_REPO": "/r/x", "KINOWO_SCALAFIX_TREE": "/t", "TMPDIR": "/s"}
        self.assertEqual(scalafix_tree.Places("/r/x", "/t", "/s"), scalafix_tree.Places.of(env, "/h"))
        self.assertEqual("/h/.cache/kinowo-scalafix/x",
                         scalafix_tree.Places.of({"KINOWO_SCALAFIX_REPO": "/r/x"}, "/h").tree)

    def test_a_dirty_checkout_is_refused_naming_its_changes_and_a_clean_one_passes(self) -> None:
        scalafix_tree.clean_checkout(None)
        scalafix_tree.clean_checkout("\n")
        with self.assertRaises(scalafix_tree.Failed) as raised:
            scalafix_tree.clean_checkout(" M a.scala\n")
        self.assertIn("\n M a.scala", str(raised.exception))


class ThreadDumpTest(unittest.TestCase):
    def test_jcmd_is_the_jdks_when_java_home_is_named(self) -> None:
        self.assertEqual("/jdk/bin/jcmd", sbt_warm_client.jcmd_of("/jdk"))
        self.assertEqual("jcmd", sbt_warm_client.jcmd_of(""))

    def test_a_main_thread_running_a_command_says_where_and_any_other_dump_says_nothing(self) -> None:
        running = '"main" #1\n   java.lang.Thread.State: RUNNABLE\n\tat sbt.Execute.runKeep(x)\n\tat tools.Foo.bar(Foo.scala:1)\n'
        self.assertEqual("(at tools.Foo.bar(Foo.scala:1))", sbt_warm_client.queued_behind(running))
        self.assertEqual("()", sbt_warm_client.queued_behind('"main" #1\n\tat sbt.Execute.runKeep(x)\n'))
        self.assertIsNone(sbt_warm_client.queued_behind('"main" #1\n\tat java.lang.Object.wait(x)\n'))
        self.assertIsNone(sbt_warm_client.queued_behind('"other" #2\n\tat sbt.Execute.runKeep(x)\n'))


class WorktreePlacesTest(unittest.TestCase):
    def test_the_environment_wins_over_the_tools_checkout_and_the_homes_cache(self) -> None:
        self.assertEqual(("/tools", "/h/.cache/kinowo-touched-tree"), touched_tree.worktree_places({}, "/tools", "/h"))
        env = {"KINOWO_TOUCHED_REPO": "/r", "KINOWO_TOUCHED_TREE_DIR": "/d"}
        self.assertEqual(("/r", "/d"), touched_tree.worktree_places(env, "/tools", "/h"))


class RegistryNextPageTest(unittest.TestCase):
    def test_the_link_header_names_the_next_page_relative_to_the_registry_and_the_last_page_has_none(self) -> None:
        pins = loaded(os.path.join(INFRA, "bin"), "oci_registry")  # next_page moved here from image_pins (034ec4d13c)
        self.assertEqual("https://r.io/v2/x/tags/list?n=1&last=b",
                         pins.next_page("https://r.io", '</v2/x/tags/list?n=1&last=b>; rel="next"'))
        self.assertIsNone(pins.next_page("https://r.io", ""))
        self.assertIsNone(pins.next_page("https://r.io", '</v2/x>; rel="prev"'))


class ProbeTargetsTest(unittest.TestCase):
    def test_only_entries_whose_labels_are_a_dict_are_targets_of_the_previous_document(self) -> None:
        probes = loaded(os.path.join(INFRA, "nix", "files"), "synthetic_probe_targets")
        good = {"targets": ["a"], "labels": {"k": "v"}}
        self.assertEqual([good], probes.labelled([good, "text", {"labels": 3}, {"targets": []}]))

    def test_the_origin_is_asked_only_when_the_edge_refused_with_403_and_an_origin_is_configured(self) -> None:
        probes = loaded(os.path.join(INFRA, "nix", "files"), "synthetic_probe_targets")
        self.assertTrue(probes.edge_refused(None, "403", "1.2.3.4"))
        self.assertFalse(probes.edge_refused("page", "403", "1.2.3.4"))
        self.assertFalse(probes.edge_refused(None, "404", "1.2.3.4"))
        self.assertFalse(probes.edge_refused(None, "403", ""))


class MainCiOverlayTest(unittest.TestCase):
    def test_the_steps_lay_mains_workflows_and_ci_scripts_over_the_commit_and_the_message_names_it(self) -> None:
        steps = identity_dispatch.main_ci_steps("origin", "abc")
        self.assertEqual(("read-tree", "abc"), tuple(steps[0]))
        self.assertEqual(("read-tree", "--prefix=scripts/ci/", "origin/main:scripts/ci"), tuple(steps[3]))
        self.assertEqual("measure: origin/main's CI over 012345678", identity_dispatch.main_ci_message(
            "measure", "origin", "0123456789abcdef"))


if __name__ == "__main__":
    unittest.main()
