"""What scripts/run-script-tests finds and selects, over an in-memory disk (script_tests_found, _changed, _floor,
_select): the self-tests under the roots (pruned and linked directories passed over, each tag read from its header), the
globs, width and requirement a header declares, the tests a change reaches, the bash files the floor holds.
Run: python3 scripts/lib/script_tests/script_tests_select_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.select import script_tests_changed as changes  # noqa: E402
from script_tests.select import script_tests_floor as floor  # noqa: E402
from script_tests.select import script_tests_found as found  # noqa: E402
from script_tests.select.script_tests_select import Options, select  # noqa: E402
from seams import tool_files  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ROOT = "/repo"


def checkout() -> Files:
    files = Files.in_memory(ROOT)
    files.write_text("scripts/tool.py", "print(1)\n")
    files.write_text("scripts/tool_test.py", "# script-test-width: 3\n# script-test-reads: data/*.json\nimport tool\n")
    files.write_text("scripts/slow-test.sh", "# script-test: manual needs a device\n# script-test-stress: yes\n")
    files.write_text("scripts/sub/deep-test.sh", "#!/bin/bash\r\n# script-test-requires: reqs.txt numpy\r\n. ../lib.sh\r\n")
    files.write_text("scripts/lib.sh", "echo lib\n")
    files.write_text("scripts/slow.sh", "echo the tool slow-test.sh is named for\n")
    files.write_text("scripts/node_modules/dep/pruned_test.py", "")
    files.write_text("scripts/linked_test.py", "")
    files.make_directories("scripts/linkdir")
    files.write_text("scripts/linkdir/inside_test.py", "")
    assert isinstance(files.disk, tool_files.InMemoryDisk)
    files.disk.links.update({files.path("scripts/linked_test.py"), files.path("scripts/linkdir")})
    return files


class FoundTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = checkout()

    def test_a_header_is_its_first_lines_without_line_ends_and_none_for_a_file_that_is_not_there(self) -> None:
        self.assertEqual(["#!/bin/bash", "# script-test-requires: reqs.txt numpy"],
                         found.header(self.files, "/repo/scripts/sub/deep-test.sh", 2))
        self.assertEqual([], found.header(self.files, "/repo/none"))
        self.assertEqual([], found.header(self.files, "/repo/scripts"))

    def test_the_self_tests_are_found_sorted_with_their_tag_pruned_and_linked_ones_passed_over(self) -> None:
        tests = found.discover(self.files, ROOT, ["scripts", "missing"])
        self.assertEqual(["scripts/slow-test.sh", "scripts/sub/deep-test.sh", "scripts/tool_test.py"],
                         [t.path for t in tests])
        self.assertEqual("manual", tests[0].tag)
        self.assertEqual("needs a device", tests[0].reason)

    def test_what_a_header_declares_is_read(self) -> None:
        self.assertEqual(3, found.declared_width(self.files, "/repo/scripts/tool_test.py"))
        self.assertEqual(1, found.declared_width(self.files, "/repo/scripts/slow-test.sh"))
        self.assertEqual(found.Requirement("reqs.txt", "numpy"),
                         found.declared_requirement(self.files, "/repo/scripts/sub/deep-test.sh"))
        self.assertTrue(found.concurrency_heavy(self.files, "/repo/scripts/slow-test.sh"))
        self.assertEqual({"scripts/tool_test.py": ["data/*.json"]},
                         found.declared_reads(self.files, ROOT, ["scripts/tool_test.py", "scripts/slow-test.sh"]))


class SelectedTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = checkout()
        self.index = changes.Index(["scripts/tool.py", "scripts/tool_test.py", "scripts/lib.sh", "scripts/sub/deep-test.sh"])
        self.tests = ["scripts/tool_test.py", "scripts/sub/deep-test.sh", "scripts/slow-test.sh"]

    def selected(self, changed: Sequence[str]) -> Tuple[str, ...]:
        derived = changes.Derived(self.files, ROOT, self.index, self.tests)
        reach = changes.reached(changed, changes.source_users(self.files, ROOT, self.index))
        selector = changes.Selector(self.files, ROOT, self.tests, reach, derived=derived)
        return tuple(t.path for t in selector.selected([found.Found(p) for p in self.tests]))

    def test_a_tool_selects_its_test_and_a_sourced_file_selects_what_sources_it(self) -> None:
        self.assertEqual(("scripts/tool_test.py",), self.selected(["scripts/tool.py"]))
        self.assertEqual(("scripts/sub/deep-test.sh",), self.selected(["scripts/lib.sh"]))

    def test_a_declared_glob_selects_the_test_declaring_it(self) -> None:
        self.assertEqual(("scripts/tool_test.py",), self.selected(["data/x.json"]))

    def test_an_extensionless_python_tool_is_read_as_a_py_for_the_globs(self) -> None:
        self.files.write_text("scripts/cli", "#!/usr/bin/env python3\n")
        self.assertEqual(["scripts/cli", "scripts/cli.py"], changes.as_read(self.files, ROOT, ["scripts/cli"]))
        self.assertEqual(["scripts/lib.sh"], changes.as_read(self.files, ROOT, ["scripts/lib.sh"]))


class FloorTest(unittest.TestCase):
    def test_bash_files_are_the_sh_and_the_extensionless_with_a_bash_shebang(self) -> None:
        files = checkout()
        files.write_text("scripts/hook", "#!/usr/bin/env bash\n")
        files.write_text("scripts/py-tool", "#!/usr/bin/env python3\n")
        self.assertEqual(["scripts/lib.sh", "scripts/hook"],
                         floor.bash_sources(files, ROOT, ["scripts/lib.sh", "scripts/hook", "scripts/py-tool",
                                                          "scripts/tool.py", "scripts/gone.sh"]))

    def test_a_file_marked_as_data_is_parsed_but_its_lines_are_never_held(self) -> None:
        files = checkout()
        files.write_text("scripts/a.sh", "mapfile x\n")
        files.write_text("scripts/data.sh", "# bash-floor: data\nmapfile x\n")
        table = floor.construct_rows("mapfile\tmapfile is bash 4\n")

        def git(args: Sequence[str]) -> Tuple[int, str]:
            if args[0] == "merge-base":
                return 0, "base\n"
            if args[0] == "ls-files":
                return 0, ""
            return 0, "+++ b/scripts/a.sh\n@@ -0,0 +1 @@\n+mapfile x\n"
        self.assertEqual(["FLOOR   scripts/a.sh:1: mapfile is bash 4: mapfile x"],
                         floor.findings(files, ROOT, lambda path: (0, ""), git, "main", ["scripts/a.sh", "scripts/data.sh"], table))
        files.write_text("floor.tsv", "mapfile\tmapfile is bash 4\n")
        self.assertEqual(["mapfile is bash 4"], [c.why for c in floor.constructs(files, "floor.tsv")])


class SelectTest(unittest.TestCase):
    def options(self, files: Files, tag: str = "") -> Options:
        return Options(files, root=ROOT, roots=["scripts"], tag=tag)

    def test_by_default_the_untagged_tests_and_a_tag_asks_for_its_own(self) -> None:
        files = checkout()
        self.assertEqual(["scripts/sub/deep-test.sh", "scripts/tool_test.py"],
                         [t.path for t in select(self.options(files), "").tests])
        self.assertEqual(["scripts/slow-test.sh"], [t.path for t in select(self.options(files, tag="manual"), "").tests])

    def test_a_filter_names_a_directory_or_a_substring(self) -> None:
        o = self.options(checkout())
        o.filters = ["sub/"]
        self.assertEqual(["scripts/sub/deep-test.sh"], [t.path for t in select(o, "").tests])


if __name__ == "__main__":
    unittest.main()
