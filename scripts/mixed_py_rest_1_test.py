#!/usr/bin/env python3
"""The pure decisions split out of the mobile store tools (mixed-py rest, batch 1): the feature card's brand, size and
settling, Chrome's command line, the listed swift cases, the simulators' list and source pruning, and the androidTest
classes found through the Files seam. Run: python3 scripts/mixed_py_rest_1_test.py"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from seams.tool_files import Files  # noqa: E402


def load(path: str, name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "..", path))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


graphics = load("android/scripts/store_graphics.py", "rest1_store_graphics")
devtest = load("android/scripts/devtest_shuffled.py", "rest1_devtest_shuffled")
swift = load("ios/scripts/swift_test_shuffled.py", "rest1_swift_test_shuffled")
ios_shots = load("ios/scripts/store_screenshots.py", "rest1_ios_store_screenshots")


class FeatureCardTest(unittest.TestCase):
    def test_the_brand_is_the_title_before_the_colon(self) -> None:
        self.assertEqual("Kinowo", graphics.brand_from("Kinowo: repertuar kin\n"))
        self.assertEqual("Showtimes", graphics.brand_from("Showtimes\n"))

    def test_a_card_of_the_exact_slot_size_is_no_refusal(self) -> None:
        self.assertEqual("", graphics.card_size_refusal("pl-PL", (graphics.WIDTH, graphics.HEIGHT)))

    def test_any_other_size_or_none_is_refused_naming_the_size(self) -> None:
        self.assertIn("pl-PL card is 10×20; Play requires exactly 1024×500", graphics.card_size_refusal("pl-PL", (10, 20)))
        self.assertIn("card is ×;", graphics.card_size_refusal("de-DE", None))

    def test_a_png_is_settled_once_it_stopped_growing_or_chrome_ended_and_it_parses(self) -> None:
        self.assertTrue(graphics.png_settled(5, 5, False, True))
        self.assertTrue(graphics.png_settled(5, 4, True, True))
        self.assertFalse(graphics.png_settled(5, 4, False, True))
        self.assertFalse(graphics.png_settled(5, 5, False, False))
        self.assertFalse(graphics.png_settled(None, None, True, True))

    def test_an_empty_file_has_no_size(self) -> None:
        self.assertIsNone(graphics.non_empty(0))
        self.assertEqual(3, graphics.non_empty(3))

    def test_chrome_is_asked_for_the_screenshot_of_the_page(self) -> None:
        argv = graphics.chrome_argv("/c", "/p.html", "/o.png", "/prof")
        self.assertEqual("/c", argv[0])
        self.assertIn("--screenshot=/o.png", argv)
        self.assertIn("--user-data-dir=/prof", argv)
        self.assertEqual("file:///p.html", argv[-1])


class AndroidTestClassesTest(unittest.TestCase):
    def test_only_kotlin_files_with_a_test_are_classes(self) -> None:
        files = Files.in_memory("/w")
        files.write_text("/src/a/B.kt", "class B { @Test fun x() {} }")
        files.write_text("/src/a/Helper.kt", "class Helper")
        files.write_text("/src/C.java", "@Test")
        self.assertEqual(["a.B"], devtest.test_classes(files, "/src"))

    def test_no_sources_directory_is_no_class(self) -> None:
        self.assertEqual([], devtest.test_classes(Files.in_memory("/w"), "/nowhere"))


class SwiftListingTest(unittest.TestCase):
    def test_a_listing_that_exited_cleanly_is_its_lines(self) -> None:
        self.assertEqual(["A/a", "B/b"], swift.listed_tests(0, "A/a\nB/b\n"))

    def test_a_failed_listing_is_none(self) -> None:
        self.assertIsNone(swift.listed_tests(1, "A/a\n"))


class SimulatorReadingsTest(unittest.TestCase):
    def test_every_simulator_of_every_runtime(self) -> None:
        text = '{"devices": {"ios17": [{"udid": "1"}], "ios18": [{"udid": "2"}, {"udid": "3"}]}}'
        self.assertEqual(["1", "2", "3"], [d["udid"] for d in ios_shots.parsed_devices(text)])

    def test_text_that_is_not_the_list_is_no_simulator(self) -> None:
        self.assertEqual([], ios_shots.parsed_devices("not json"))
        self.assertEqual([], ios_shots.parsed_devices('{"other": 1}'))

    def test_build_outputs_are_no_sources(self) -> None:
        self.assertEqual(["Sources", "Tests"], ios_shots.sources_in(["Sources", "build", ".build", "store", "Tests"]))
        self.assertEqual([os.path.join("d", "a")], ios_shots.joined("d", ["a"]))


if __name__ == "__main__":
    unittest.main()
