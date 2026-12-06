"""scripts/regenerate_tool_catalogue.py over scratch repositories whose scripts/tool_catalogue.py renders docs/tools.md
from tools.list: a rebase that left the page stale gets a commit of its own, a current page none, a catalogue that fails
none."""
from __future__ import annotations

import os
import sys
import unittest
import subprocess

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

TOOL = os.path.join(os.path.dirname(os.path.abspath(__file__)), "regenerate_tool_catalogue.py")
RENDER = 'import shutil, sys\nif "BROKEN" in open("tools.list").read():\n    sys.exit(3)\nshutil.copy("tools.list", "docs/tools.md")\n'


class RegenerateToolCatalogueTest(cli_harness.ScratchRepositoryCase):
    def setUp(self) -> None:
        super().setUp()
        self.commit({"scripts/tool_catalogue.py": RENDER, "tools.list": "a\n", "docs/tools.md": "a\n"}, "base")

    def run_tool(self) -> "subprocess.CompletedProcess[str]":
        """The tool from the scratch repository as the landing lane runs it, committing under the harness's identity
        (isolated_env: a container with no git config has none, and run_python drops every GIT_* variable)."""
        env = cli_harness.isolated_env(os.environ)
        return subprocess.run([sys.executable, "-I", "-B", TOOL], cwd=self.repo, env=env, capture_output=True, text=True)

    def commits(self) -> int:
        return int(cli_harness.scratch_git(self.repo, "rev-list", "--count", "HEAD").strip())

    def test_a_stale_page_is_regenerated_in_a_commit_of_its_own(self) -> None:
        self.commit({"tools.list": "a\nb\n"}, "a tool main added")
        before = self.commits()
        done = self.run_tool()
        self.assertEqual(0, done.returncode, done.stderr)
        self.assertEqual(before + 1, self.commits())
        self.assertEqual("docs/tools.md regenerated after rebase",
                         cli_harness.scratch_git(self.repo, "log", "-1", "--format=%s").strip())
        self.assertEqual("docs/tools.md", cli_harness.scratch_git(self.repo, "show", "--name-only", "--format=", "HEAD").strip())
        self.assertEqual("", cli_harness.scratch_git(self.repo, "status", "--porcelain").strip())

    def test_a_current_page_adds_no_commit(self) -> None:
        before = self.commits()
        done = self.run_tool()
        self.assertEqual((0, before), (done.returncode, self.commits()))
        self.assertIn("is current", done.stdout)

    def test_a_catalogue_that_fails_adds_no_commit_and_never_fails_the_land(self) -> None:
        self.commit({"tools.list": "BROKEN\n"}, "broken")
        before = self.commits()
        done = self.run_tool()
        self.assertEqual((0, before), (done.returncode, self.commits()))
        self.assertIn("did not regenerate", done.stdout)


if __name__ == "__main__":
    unittest.main()
