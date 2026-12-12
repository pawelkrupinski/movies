#!/usr/bin/env python3
"""tooling_closure.py: a tool's hashed files are its whole import closure -- its own scripts/ modules and the scripts/lib and
scripts/ci modules it imports -- so a module split out of it or a new import is covered without a list edit; a module it
never imports and test files are not the tool's."""
from __future__ import annotations

import hashlib
import os
import sys
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from harness import tooling_closure  # noqa: E402
from seams import tool_files  # noqa: E402

TREE = {
    "scripts/tool_cli.py": "import tool_cli_flow\nfrom tool_cli_context import Context\nimport tool_process\n",
    "scripts/tool_cli_flow.py": "import tool_cli_verdict\nfrom judging import judgements\n",
    "scripts/tool_cli_verdict.py": "import os\n",
    "scripts/tool_cli_context.py": "",
    "scripts/tool_cli_unrelated.py": "",
    "scripts/tool_publisher.py": "import publishing\n",
    "scripts/lib/tool_process.py": "",
    "scripts/lib/unrelated.py": "",
    "scripts/lib/judging/judgements.py": "import report_fields\n",
    "scripts/ci/report_fields.py": "",
    "scripts/ci/publishing.py": "",
    "scripts/ci/publishing_test.py": "",
    "scripts/tool.sh": "#!/bin/sh\n",
}


def checkout(changed: Dict[str, str]) -> tool_files.Files:
    files = tool_files.Files.in_memory(base="/repo")
    for path, text in {**TREE, **changed}.items():
        files.write_text(f"/repo/{path}", text)
    return files


def own(files: tool_files.Files) -> List[str]:
    return tooling_closure.own_files(files, "/repo", ["scripts/tool_cli.py"], extra=["scripts/tool.sh", "scripts/tool_publisher.py"])


def key(changed: Dict[str, str]) -> str:
    """A key over the closure's names and contents, as the tools' hashes are."""
    files = checkout(changed)
    return hashlib.sha256("".join(f"{p}\n{files.read_text(f'/repo/{p}')}" for p in own(files)).encode()).hexdigest()


class ToolingClosureTest(unittest.TestCase):
    def test_the_closure_holds_the_tools_modules_and_the_lib_and_ci_modules_it_imports(self) -> None:
        self.assertEqual(["scripts/ci/publishing.py", "scripts/ci/report_fields.py", "scripts/lib/judging/judgements.py",
                          "scripts/lib/tool_process.py", "scripts/tool.sh", "scripts/tool_cli.py", "scripts/tool_cli_context.py",
                          "scripts/tool_cli_flow.py", "scripts/tool_cli_verdict.py", "scripts/tool_publisher.py"],
                         own(checkout({})))

    def test_a_lib_or_ci_module_the_tool_imports_changes_the_key(self) -> None:
        for path in ("scripts/lib/judging/judgements.py", "scripts/ci/report_fields.py", "scripts/ci/publishing.py"):
            self.assertNotEqual(key({}), key({path: "CHANGED = 1\n"}), path)

    def test_a_module_the_tool_never_imports_leaves_the_key_alone(self) -> None:
        for path in ("scripts/lib/unrelated.py", "scripts/tool_cli_unrelated.py", "scripts/ci/publishing_test.py"):
            self.assertEqual(key({}), key({path: "CHANGED = 1\n"}), path)

    def test_a_root_the_checkout_lacks_is_left_out(self) -> None:
        files = checkout({})
        self.assertEqual(["scripts/tool_cli_verdict.py"],
                         tooling_closure.own_files(files, "/repo", ["scripts/tool_cli_verdict.py"], extra=["scripts/gone"]))


REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
sys.path.insert(0, os.path.join(REPO, "scripts"))
import identity_measure_cli_results as measure  # noqa: E402
import identity_what_if_cli_context as what_if  # noqa: E402


class RealToolsClosureTest(unittest.TestCase):
    """The checkout's own tools: every module the measure and the what-if import is in their keys, and nothing else."""

    def test_the_what_if_hash_covers_its_split_modules_the_lib_and_ci_modules_it_imports_and_no_test(self) -> None:
        keyed = what_if.own_files(REPO)
        for path in ("scripts/lib/identity_tooling/identity_what_if_attribution.py", "scripts/identity_what_if_takes.py",
                     "scripts/identity_what_if_cli_verdict.py", "scripts/ci/identity_takes.py", "scripts/ci/identity_takes_diff.py",
                     "scripts/ci/identity_judgements.py", "scripts/lib/tool_process.py", "scripts/identity_stamp_carry.py",
                     "scripts/lib/identity_tooling/ci/identity_kept_jvms.py", "scripts/lib/identity_tooling/identity_tools.py"):
            self.assertIn(path, keyed)
        self.assertEqual([], [p for p in keyed if p.endswith("_test.py")])

    def test_the_measure_hash_covers_the_lib_and_ci_modules_it_imports_and_of_the_what_if_only_its_transient_judge(self) -> None:
        keyed = measure.tooling_paths(tool_files.Files.here())
        for path in ("scripts/identity_measure_cli_results.py", "scripts/ci/identity_judgements.py", "scripts/ci/identity_takes.py",
                     "scripts/ci/identity_impact.py", "scripts/lib/identity_tooling/identity_measure_refs.py",
                     "scripts/lib/vcs/tool_github.py", "scripts/ci/identity_takes_check_paths.py"):
            self.assertIn(path, keyed)
        self.assertIn("scripts/lib/identity_tooling/identity_what_if_transient.py", keyed)
        self.assertEqual([], [p for p in keyed if "what_if" in p and os.path.dirname(p) == "scripts"])
        self.assertEqual([], [p for p in keyed if p.endswith("_test.py")])

    def test_neither_hash_covers_a_lib_module_the_tools_never_import(self) -> None:
        for keyed in (what_if.own_files(REPO), measure.tooling_paths(tool_files.Files.here())):
            self.assertNotIn("scripts/lib/web_templates/twirl_scripts.py", keyed)


if __name__ == "__main__":
    unittest.main()
