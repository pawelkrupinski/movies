#!/usr/bin/env python3
"""The pure decisions split out of effectful tools (mixed-py batch 34): the bisect's pathspecs and unfinished-search
lines, the pin guard's tree / findings files / recorded time, a hermetic pair's line, an iOS simulator's pick and a
swift test's alone-outcome. Run: python3 .github/scripts/mixed_py_34_test.py"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(ROOT, "scripts", "lib"))
import convergence_bisect as bisect  # noqa: E402
import convergence_publish_pin as pin  # noqa: E402
import convergence_setup as setup  # noqa: E402


def load(path: str, name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, os.path.join(ROOT, path))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


ios_shots = load("ios/scripts/store_screenshots.py", "ios_store_screenshots_34")
ios_swift = load("ios/scripts/swift_test_shuffled.py", "ios_swift_test_shuffled_34")


class BisectDecisions(unittest.TestCase):
    def test_pathspecs_drop_comments_blanks_and_the_glob_tail(self) -> None:
        lines = ["# paths\n", "\n", "common/src/main/**\n", "build.sbt\n", "  # indented\n"]
        self.assertEqual(["common/src/main/", "build.sbt"], bisect.pathspecs_of(lines))

    def test_undecided_until_only_the_newest_bad_is_left(self) -> None:
        self.assertFalse(bisect.undecided(["b"], "b"))
        self.assertFalse(bisect.undecided([], "b"))
        self.assertTrue(bisect.undecided(["b", "a"], "b"))

    def test_stop_lines_mark_a_skipped_commit_untested(self) -> None:
        lines = bisect.stop_lines(["b", "a"], ["a"], ["`b` one (x)", "`a` two (y)"], "2", "3", "90")
        self.assertEqual(["Stopped after 2 replay(s) (cap: 3 replays, 90 min). The first bad commit is one of:", "",
                          "- `b` one (x)", "- `a` two (y) — untested (the sample could not run here)"], lines)


class PinDecisions(unittest.TestCase):
    def test_pinned_tree_is_the_recordings_own_copy(self) -> None:
        names = ["enrichment-pl-8.tar.zst", "enrichment-pl-9.tar.gz", "enrichment-de-9.tar.zst"]
        self.assertEqual("enrichment-pl-9.tar.gz", pin.pinned_tree(names, "pl", "9"))
        self.assertEqual("", pin.pinned_tree(names, "uk", "9"))

    def test_served_files_are_the_countrys_sorted(self) -> None:
        paths = ["/d/pl-served-b.txt", "/d/de-served-a.txt", "/d/x/pl-served-a.txt", "/d/x/pl-other.txt", "/pl-served-d/x.txt"]
        self.assertEqual(["/d/pl-served-b.txt", "/d/x/pl-served-a.txt"], pin.served_files("pl", paths))

    def test_recorded_time_of_the_run_or_nothing(self) -> None:
        text = "8 2026-01-01T00:00:00Z\n9 2026-02-02T00:00:00Z\n9\n"
        self.assertEqual("2026-02-02T00:00:00Z", pin.recorded_in(text, "9"))
        self.assertEqual("", pin.recorded_in(text, "7"))


class PairLine(unittest.TestCase):
    def test_fills_follow_the_tree_only_when_there_are_some(self) -> None:
        self.assertEqual("1 t tree f1,f2", setup.pair_line("1", "t", "tree", "f1,f2"))
        self.assertEqual("1 t tree", setup.pair_line("1", "t", "tree", ""))


class SimulatorPick(unittest.TestCase):
    DEVICES = [{"name": "iPad", "udid": "A", "state": "Shutdown"}, {"name": "iPad", "udid": "B", "state": "Booted"},
               {"name": "iPhone", "udid": "C", "state": "Shutdown"}]

    def test_a_booted_simulator_is_preferred(self) -> None:
        self.assertEqual("B", ios_shots.preferred_udid(self.DEVICES, "iPad"))
        self.assertEqual("C", ios_shots.preferred_udid(self.DEVICES, "iPhone"))
        self.assertEqual("", ios_shots.preferred_udid(self.DEVICES, "Watch"))

    def test_state_of_an_unlisted_udid_is_empty(self) -> None:
        self.assertEqual("Booted", ios_shots.state_of(self.DEVICES, "B"))
        self.assertEqual("", ios_shots.state_of(self.DEVICES, "Z"))


class AloneOutcome(unittest.TestCase):
    def test_exactly_one_test_run_passes_silently(self) -> None:
        self.assertEqual((True, ""), ios_swift.alone_outcome(0, "1", "T/a", "ok\n"))

    def test_exit_zero_with_another_count_says_what_ran(self) -> None:
        passed, said = ios_swift.alone_outcome(0, "", "T/a", "out\n")
        self.assertFalse(passed)
        self.assertEqual(f"{ios_swift.NAME}: expected exactly 1 test to run, saw none\nFAILED alone: T/a\nout\n", said)

    def test_a_failing_exit_keeps_only_the_last_forty_lines(self) -> None:
        output = "".join(f"l{i}\n" for i in range(50))
        passed, said = ios_swift.alone_outcome(1, "1", "T/a", output)
        self.assertFalse(passed)
        self.assertTrue(said.startswith("FAILED alone: T/a\nl10\n"))
        self.assertTrue(said.endswith("l49\n"))


if __name__ == "__main__":
    unittest.main()
