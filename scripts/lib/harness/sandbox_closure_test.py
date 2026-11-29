#!/usr/bin/env python3
"""scripts/lib/harness/sandbox_closure.py: a tool and every module its imports reach, and the commands a `# sandbox-runs:`
line names (no import reaches a command run as a child) with the modules theirs reach. Run: python3 scripts/lib/harness/sandbox_closure_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sandbox_closure  # noqa: E402

TREE: Dict[str, str] = {
    "scripts/tool.py": "# sandbox-runs: scripts/gate scripts/gate_cli.py\nimport helper\n",
    "scripts/lib/helper.py": "import os\n",
    "scripts/gate": "#!/bin/sh\nexec python3 gate_cli.py\n",
    "scripts/gate_cli.py": "import gate_run\n",
    "scripts/gate_run.py": "import sys\n",
    "scripts/unrelated.py": "import sys\n",
}


class SandboxClosureTest(unittest.TestCase):
    def closure(self, *tools: str) -> list:
        return sandbox_closure.closure(lambda p: TREE[p], lambda p: p in TREE, tools)

    def test_imports_are_followed_and_nothing_else_is_taken(self) -> None:
        self.assertEqual(["scripts/lib/helper.py"], self.closure("scripts/lib/helper.py"))
        self.assertNotIn("scripts/unrelated.py", self.closure("scripts/tool.py"))

    def test_a_command_a_file_says_it_runs_comes_with_the_modules_it_imports(self) -> None:
        self.assertEqual({"scripts/tool.py", "scripts/lib/helper.py", "scripts/gate", "scripts/gate_cli.py",
                          "scripts/gate_run.py"}, set(self.closure("scripts/tool.py")))


if __name__ == "__main__":
    unittest.main()
