#!/usr/bin/env python3
"""dead_code.py: the deadCode rows ranked -- unreferenced before test-only, classes before methods, the largest first --
with each candidate's size read from its source (a class to its last indented line, a method to its closing line), and
a name it cannot find sized `?`."""

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import dead_code  # noqa: E402
from seams.tool_files import Files  # noqa: E402

SOURCE = """package tools

object HttpRead {
  def checkJsonObject(body: String): Int =
    body.length

  def checkJsonArray(body: String): Int = {
    val trimmed = body.trim
    trimmed.length
  }
}

final class Leftover(x: Int) {
  def twice: Int = x * 2
}
"""


class RankTest(unittest.TestCase):
    def rows(self, files):
        src = "http/src/main/scala/tools/HttpRead.scala"
        files.write_text("/repo/" + src, SOURCE)
        files.write_text("/repo/rows.tsv", f"method\ttest-only\ttools.HttpRead.checkJsonObject\thttp\t{src}\n"
                         f"method\tunreferenced\ttools.HttpRead.checkJsonArray\thttp\t{src}\n"
                         f"method\tunreferenced\ttools.HttpRead.vanished\thttp\t{src}\n"
                         f"class\tunreferenced\ttools.Leftover\thttp\t{src}\n")
        return dead_code.read_rows(files, "/repo/rows.tsv")

    def test_unreferenced_classes_lead_then_methods_by_size_then_test_only(self):
        files = Files.in_memory()
        ranked = dead_code.ranked(files, self.rows(files), "/repo")
        self.assertEqual([(r["name"], r["lines"]) for r in ranked], [
            ("tools.Leftover", 3), ("tools.HttpRead.checkJsonArray", 4), ("tools.HttpRead.vanished", 0),
            ("tools.HttpRead.checkJsonObject", 2)])

    def test_a_source_that_is_not_there_is_sized_unknown_not_an_error(self):
        files = Files.in_memory()
        files.write_text("/repo/rows.tsv", "class\tunreferenced\ttools.Gone\thttp\thttp/Gone.scala\n")
        ranked = dead_code.ranked(files, dead_code.read_rows(files, "/repo/rows.tsv"), "/repo")
        self.assertEqual([(r["name"], r["lines"]) for r in ranked], [("tools.Gone", 0)])

    def test_the_report_sections_and_counts(self):
        files = Files.in_memory()
        out = dead_code.report(dead_code.ranked(files, self.rows(files), "/repo"))
        self.assertEqual(out[0], "# dead-code: 3 unreferenced, 1 test-only")
        self.assertIn("| 1 | class | `tools.Leftover` | 3 | http/src/main/scala/tools/HttpRead.scala |", out)
        self.assertIn("| 3 | method | `tools.HttpRead.vanished` | ? | http/src/main/scala/tools/HttpRead.scala |", out)

    def test_an_empty_list_says_none(self):
        self.assertIn("(none)", dead_code.report([]))


if __name__ == "__main__":
    unittest.main()
