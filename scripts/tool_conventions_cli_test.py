#!/usr/bin/env python3
"""scripts/tool-conventions, black-box (cli_harness), the parts the shell spec (scripts/tool-conventions-test.sh) does not
hold: the usage text of a header read byte for byte as the frozen library reads it (KINOWO_TOOL_CONVENTIONS_LEGACY=1:
the same command line, the same bytes), and the local Mongo's port and URI.
Run: python3 scripts/tool_conventions_cli_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

HEADERS = ("scripts/ci-wait", "scripts/python-venv", "scripts/dead-code", "scripts/jvm-gate", "scripts/tool-conventions")


class ToolConventionsCliTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts", "tool-conventions")

    def both(self, *args: str, extra: "dict[str, str] | None" = None) -> "tuple[cli_harness.Done, cli_harness.Done]":
        return (self.run_tool(*args, env=extra),
                self.run_tool(*args, env={**(extra or {}), "KINOWO_TOOL_CONVENTIONS_LEGACY": "1"}))

    def test_a_header_is_read_as_the_frozen_library_reads_it(self) -> None:
        for header in HEADERS:
            current, legacy = self.both("usage-from-header", os.path.join(cli_harness.ROOT, header))
            self.assertEqual(0, current.code, current.output)
            self.assertEqual((legacy.code, legacy.stdout), (current.code, current.stdout), header)

    def test_the_header_stops_before_the_first_set_line_and_drops_a_leading_blank_line(self) -> None:
        tool = self.write("demo", "#!/usr/bin/env bash\n#\n# Purpose: x\n# Usage: demo\n#\n#   --flag  a flag\nset -euo pipefail\necho hi\n")
        current, legacy = self.both("usage-from-header", tool)
        self.assertEqual("Purpose: x\nUsage: demo\n\n  --flag  a flag\n", current.stdout)
        self.assertEqual(legacy.stdout, current.stdout)

    def test_the_local_mongo_is_the_mirrors_port_unless_one_is_given(self) -> None:
        for extra, port in (({}, "28017"), ({"LOCAL_MIRROR_PORT": "29999"}, "29999")):
            current, legacy = self.both("local-mongo-uri", "db1", extra={"LOCAL_MIRROR_PORT": None, **extra})
            self.assertEqual(f"mongodb://127.0.0.1:{port}/db1?directConnection=true\n", current.stdout)
            self.assertEqual(legacy.stdout, current.stdout)
        self.assertEqual("28017\n", self.run_tool("local-mongo-port", env={"LOCAL_MIRROR_PORT": None}).stdout)

    def test_an_unknown_command_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.run_tool("frobnicate").code)


if __name__ == "__main__":
    unittest.main()
