#!/usr/bin/env python3
# script-test-reads: *.sh *.py scripts/* .github/workflows/* .github/actions/* .github/scripts/* infra/bin/* infra/nix/bin/* android/scripts/* ios/scripts/* tools/* CLAUDE.md .claude/skills/* docs/tools.md
"""tool_catalogue.py: every tool states its purpose, the catalogue is rendered from those lines and the repository's
callers, and --check fails on a tool without one or a stale docs/tools.md -- here; this repository's own page is held by the
pre-push `catalogue` check, its purposes by the last test."""

from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import tool_catalogue as tc  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

REPO = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))


def on(root: str) -> Files:
    """The real checkout or scratch repository at `root`, as tool_catalogue reads it."""
    return Files(LocalDisk(), root)


def tracked(root: str) -> list[str]:
    """What git tracks at `root` and exists there, as tool_catalogue reads it once."""
    return tc.git_files(on(root), tool_git.Git(tool_process.SubprocessRunner(), os.environ, root))


def main(*argv: str) -> int:
    return tc.main(list(argv), tool_process.SubprocessRunner(), os.environ)


class Scratch:
    """A throwaway git repository whose index holds the files written into it, made and staged through the isolated
    git of cli_harness.ToolCase (scratch-git.sh's scratch_git), so no hook's GIT_DIR reaches the shared repository."""

    def __init__(self, case: cli_harness.ToolCase) -> None:
        self.case = case
        self.root = case.repo("scratch")

    def write(self, path: str, text: str, executable: bool = False) -> None:
        full = os.path.join(self.root, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w", encoding="utf-8") as handle:
            handle.write(text)
        if executable:
            os.chmod(full, 0o755)
        self.case.git(self.root, "add", path)


class PurposeTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        self.scratch = Scratch(self)

    def purpose(self, path: str, text: str) -> object:
        self.scratch.write(path, text)
        return tc.purpose_of(on(self.scratch.root), path)

    def test_a_purpose_line_in_the_header_is_the_purpose(self) -> None:
        self.assertEqual(self.purpose("scripts/a.sh", "#!/bin/bash\n# Purpose: Do the one thing.\nset -e\n"),
                         "Do the one thing.")

    def test_a_python_docstring_s_first_line_is_the_purpose(self) -> None:
        self.assertEqual(self.purpose("scripts/b.py", '#!/usr/bin/env python3\n"""Count the rows.\n\nMore."""\n'),
                         "Count the rows.")

    def test_an_action_s_folded_description_is_read_to_its_first_sentence(self) -> None:
        text = "name: x\ndescription: >-\n  Restore the cache, from the runner's copy. Then more.\nruns:\n  using: composite\n"
        self.assertEqual(self.purpose(".github/actions/x/action.yml", text), "Restore the cache, from the runner's copy")

    def test_a_header_comment_without_a_purpose_line_is_no_purpose(self) -> None:
        self.assertIsNone(self.purpose("scripts/c.sh", "#!/bin/bash\n# Does a thing.\n"))


class CheckTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        self.scratch = Scratch(self)
        self.scratch.write("scripts/tool.sh", "#!/bin/bash\n# Purpose: The tool.\n", executable=True)
        self.scratch.write(".github/workflows/w.yml", "# Purpose: The workflow.\non:\n  push:\njobs:\n  a:\n"
                                                      "    steps:\n      - run: scripts/tool.sh\n")

    def test_a_tool_without_a_purpose_fails_the_check_naming_it(self) -> None:
        self.scratch.write("scripts/bare.sh", "#!/bin/bash\necho\n")
        main("--root", self.scratch.root)
        self.assertEqual([p.split(":")[0] for p in tc.problems(on(self.scratch.root), tracked(self.scratch.root))], ["scripts/bare.sh"])

    def test_a_stale_catalogue_fails_the_check_until_it_is_regenerated(self) -> None:
        self.assertEqual(main("--root", self.scratch.root, "--check"), 1)
        self.assertEqual(main("--root", self.scratch.root), 0)
        self.assertEqual(main("--root", self.scratch.root, "--check"), 0)
        self.scratch.write("scripts/new.sh", "#!/bin/bash\n# Purpose: A new tool.\n")
        self.assertIn("docs/tools.md is stale", " ".join(tc.problems(on(self.scratch.root), tracked(self.scratch.root))))

    def test_the_purpose_problems_leave_out_a_stale_page_a_land_regenerates(self) -> None:
        """A stale page is `agentctl land`'s to regenerate (scripts/land-before-queue), so a self-test over a tree must
        not refuse it; a tool without a purpose is nobody's to regenerate and stays."""
        self.assertIn("docs/tools.md is stale", " ".join(tc.problems(on(self.scratch.root), tracked(self.scratch.root))))
        self.assertEqual(tc.purpose_problems(on(self.scratch.root), tracked(self.scratch.root)), [])
        self.scratch.write("scripts/bare.sh", "#!/bin/bash\necho\n")
        self.assertEqual([p.split(":")[0] for p in tc.purpose_problems(on(self.scratch.root), tracked(self.scratch.root))], ["scripts/bare.sh"])

    def test_the_catalogue_names_a_tool_s_workflow_caller_how_it_runs_and_its_class(self) -> None:
        self.scratch.write(tc.MIGRATION_CLASSES, "# path\tclass\nscripts/tool.sh\tKEEP\n")
        row = [t for t in tc.catalogue(on(self.scratch.root), tracked(self.scratch.root)) if t.path == "scripts/tool.sh"][0]
        self.assertEqual((row.purpose, row.run_as, row.callers, row.migration),
                         ("The tool.", "scripts/tool.sh", "wf w", "KEEP"))

    def test_the_workflow_runs_on_its_triggers(self) -> None:
        row = [t for t in tc.catalogue(on(self.scratch.root), tracked(self.scratch.root)) if t.path == ".github/workflows/w.yml"][0]
        self.assertEqual(row.run_as, "workflow: push")


class AreaAndAgentctlTest(unittest.TestCase):
    def test_each_tool_falls_in_its_area(self) -> None:
        self.assertEqual([tc.area_of(p) for p in ("scripts/hooks/pre-push", "scripts/identity-slice",
                                                  "scripts/local-mirror/mirror.sh", "infra/bin/check",
                                                  "android/scripts/devtest.sh", "tools/devpanel/panel_test.py")],
                         ["Landing and CI", "Identity", "Mirror and data", "Infra and deploy", "Mobile", "Dev"])

    def test_agentctl_names_a_tool_by_its_path_or_a_distinctive_basename_only(self) -> None:
        text = "run scripts/sbt-warm, then check the stall-watch.sh output"
        self.assertEqual([tc.named_in(p, text) for p in ("scripts/sbt-warm", "scripts/stall-watch.sh", "infra/bin/check")],
                         [True, True, False])


class ThisRepositoryTest(unittest.TestCase):
    def test_every_tool_here_has_a_purpose(self) -> None:
        # not the page's currency: `agentctl land` regenerates a stale docs/tools.md after its rebase, and the pre-push
        # `catalogue` check (scripts/tool_catalogue.py --check) holds it on a hand push and on land's own dry run
        self.assertEqual(tc.purpose_problems(on(REPO), tracked(REPO)), [])


if __name__ == "__main__":
    unittest.main()
