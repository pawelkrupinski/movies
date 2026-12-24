"""The fixture's pure parts (identity_slice_cli_fixture.py): which processes are a JVM's keeper, whose children run a
command, what a stand-in Zinc build writes -- over values, no process table and no disk."""
from __future__ import annotations

import os
import signal
import subprocess
import tempfile
import unittest

import identity_slice_cli_fixture as fixture
import ps_table


def proc(pid: int, ppid: int, args: str) -> ps_table.Process:
    return ps_table.Process(pid, ppid, args)


class KeepersAmongTest(unittest.TestCase):
    def test_the_keeper_is_named_not_the_subshell_of_its_poll(self) -> None:
        table = [proc(10, 1, "bash identity-slice --keep-served 4242"), proc(11, 10, "bash identity-slice --keep-served 4242")]
        self.assertEqual([10], fixture.keepers_among(table, 4242))

    def test_a_longer_jvm_number_is_no_match(self) -> None:
        table = [proc(10, 1, "bash identity-slice --keep-served 4242")]
        self.assertEqual([], fixture.keepers_among(table, 424))

    def test_two_keepers_of_one_jvm_are_both_listed_sorted(self) -> None:
        table = [proc(20, 1, "x --keep-served 7"), proc(10, 1, "y --keep-served 7")]
        self.assertEqual([10, 20], fixture.keepers_among(table, 7))


class ChildrenAmongTest(unittest.TestCase):
    def test_children_running_the_command_by_its_first_word(self) -> None:
        table = [proc(2, 1, "/bin/bash -c x"), proc(3, 1, "sleep 5"), proc(4, 9, "bash"), proc(1, 0, "init")]
        self.assertEqual({2}, fixture.children_among(table, 1, "bash"))


class KillIfRunningTest(unittest.TestCase):
    def test_a_pid_already_gone_is_no_failure(self) -> None:
        gone = subprocess.Popen(["true"])
        gone.wait()
        fixture.kill_if_running(gone.pid)

    def test_a_running_process_is_ended(self) -> None:
        running = subprocess.Popen(["sleep", "30"])
        fixture.kill_if_running(running.pid)
        self.assertEqual(-signal.SIGKILL, running.wait(timeout=10))

    def test_the_real_xargs_is_a_path(self) -> None:
        self.assertTrue(fixture.real_xargs().endswith("xargs"))


class StandInXargsTest(unittest.TestCase):
    def test_it_removes_the_input_file_it_makes(self) -> None:
        with tempfile.TemporaryDirectory() as scratch:
            for name, body in (("xargs", fixture.XARGS % "/usr/bin/xargs"),
                               ("mktemp", '#!/bin/sh\nf="$TMPDIR/made.$$"; : > "$f"; echo "$f"\n')):  # GNU's: $TMPDIR honoured
                with open(os.path.join(scratch, name), "w") as handle:
                    handle.write(body)
                os.chmod(os.path.join(scratch, name), 0o755)
            done = subprocess.run([os.path.join(scratch, "xargs"), "true"], input="a\n", text=True,
                                  env={**os.environ, "TMPDIR": scratch, "PATH": scratch + os.pathsep + os.environ["PATH"]})
            self.assertEqual((0, ["mktemp", "xargs"]), (done.returncode, sorted(os.listdir(scratch))))


class ZincStandInTest(unittest.TestCase):
    def test_each_class_comes_with_its_tasty_file(self) -> None:
        self.assertEqual({"classes/a/B.class": "class\n", "classes/a/B.tasty": "tasty\n"},
                         fixture.zinc_class_files(["a/B.class"]))

    def test_the_analysis_lists_the_products_then_the_source(self) -> None:
        body = fixture.zinc_analysis("common", ["a/B.class"])
        self.assertLess(body.index(b"classes/a/B.class"), body.index(b"Source.scala"))
        self.assertIn(b"${BASE}/common/target/scala-3.x/classes/a/B.class", body)

    def test_tool_files_read_the_tools_own_list(self) -> None:
        listed = fixture.tool_files()
        self.assertTrue(listed)
        self.assertTrue(all(not line.startswith("#") and line == line.strip() for line in listed), os.getcwd())


if __name__ == "__main__":
    unittest.main()
