#!/usr/bin/env python3
"""Tests for scripts/ci/convergence_paths.py over a scratch tree. Run: python3 scripts/ci/convergence_paths_test.py"""
import importlib.util
import os
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("cp", os.path.join(HERE, "convergence_paths.py"))
cp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cp)


class Generate(unittest.TestCase):
    def setUp(self):
        self.root = tempfile.mkdtemp()
        self.write(".github/convergence-paths.txt", "# hand\nworker/src/main/**\n.github/actions/whole/**\n")
        self.write(".github/workflows/identity-model-convergence.yml",
                   "jobs:\n  a:\n    steps:\n      - uses: ./.github/actions/setup\n      - uses: ./.github/actions/whole\n"
                   "      # scripts/ci/commented.sh\n      - uses: ./.github/actions/convergence-bisect-request\n")
        self.write(".github/workflows/country-convergence-leg.yml", "")
        self.write(".github/actions/setup/action.yml", "runs:\n  steps:\n    - run: scripts/ci/helper.sh\n")
        self.write(".github/actions/whole/action.yml", "runs:\n  steps:\n    - run: scripts/ci/whole-helper.sh\n")
        self.write(".github/actions/convergence-bisect-request/action.yml", "runs:\n  steps:\n    - run: scripts/ci/after.py\n")
        for f in ("scripts/ci/helper.sh", "scripts/ci/whole-helper.sh", "scripts/ci/after.py", "scripts/ci/commented.sh"):
            self.write(f, "")

    def write(self, path, text):
        full = os.path.join(self.root, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w") as f:
            f.write(text)

    def read(self):
        with open(os.path.join(self.root, cp.PATHS)) as f:
            return f.read()

    def test_write_lists_what_the_workflows_run_transitively_and_check_then_passes(self):
        self.assertEqual(cp.main(["--root", self.root, "--check"]), 1)
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        self.assertIn(".github/actions/setup/action.yml", block)
        self.assertIn("scripts/ci/helper.sh", block)
        self.assertIn("scripts/ci/whole-helper.sh", block, "a file a whole-listed action runs is still listed")
        self.assertEqual(cp.main(["--root", self.root, "--check"]), 0)

    def test_hand_listed_paths_comments_and_after_the_verdict_files_stay_out(self):
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        self.assertNotIn(".github/actions/whole/action.yml", block, "covered by the hand-written glob")
        self.assertNotIn("scripts/ci/commented.sh", block)
        self.assertNotIn("scripts/ci/after.py", block)
        self.assertTrue(self.read().startswith("# hand\nworker/src/main/**\n"))

    def test_a_wildcard_in_a_workflow_names_every_file_it_matches_less_its_exclusions(self):
        self.write(".github/workflows/country-convergence-leg.yml",
                   "patterns: |\n  scripts/tool_*.py\n  !scripts/tool_*_test.py\n  .github/actions/whole/**\n")
        for f in ("scripts/tool_a.py", "scripts/tool_b.py", "scripts/tool_a_test.py"):
            self.write(f, "")
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        self.assertIn("scripts/tool_a.py", block)
        self.assertIn("scripts/tool_b.py", block, "a new member of the family is listed with no edit")
        self.assertNotIn("scripts/tool_a_test.py", block)

    def test_a_module_a_run_script_imports_is_listed_transitively_though_no_workflow_names_it(self):
        """2026-12-12: the block followed only the paths the files NAME, so the 23 scripts/ and scripts/ci modules the
        legs' tools import (identity_impact, trailers, header_tsv...) were missing -- a change to one dispatched no
        convergence run, bisected past it and reused a stale verdict."""
        self.write(".github/actions/setup/action.yml", "runs:\n  steps:\n    - run: python3 scripts/ci/helper.py\n")
        self.write("scripts/ci/helper.py", "import helper_values\nfrom harness import closure_thing\n")
        self.write("scripts/ci/helper_values.py", '"""Prose naming scripts/ci/prose.sh."""\nimport deeper\n')
        self.write("scripts/ci/deeper.py", "")
        self.write("scripts/ci/prose.sh", "")
        self.write("scripts/lib/harness/closure_thing.py", "")
        self.write("scripts/ci/after.py", "import after_only\n")
        self.write("scripts/ci/after_only.py", "")
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        for imported in ("scripts/ci/helper_values.py", "scripts/ci/deeper.py", "scripts/lib/harness/closure_thing.py"):
            self.assertIn(imported, block)
        self.assertNotIn("scripts/ci/prose.sh", block, "an imported module's prose names nothing: only its imports run")
        self.assertNotIn("scripts/ci/after_only.py", block, "what only an after-the-verdict file imports stays out")
        self.assertEqual(cp.main(["--root", self.root, "--check"]), 0)

    def test_another_list_s_generated_block_names_nothing_its_hand_entries_and_their_imports_do(self):
        """A list the legs read (harness-aa-paths.txt) carries path_list_imports.py's block of what its hand entries
        import: derived data, whose own prose names nothing a leg runs (2026-12-12: followed, it listed pure_move_*)."""
        self.write(".github/actions/setup/action.yml", "runs:\n  steps:\n    - run: python3 scripts/ci/aa.py .github/aa-paths.txt\n")
        self.write(".github/aa-paths.txt", "scripts/ci/harness.py\n# BEGIN GENERATED by scripts/ci/path_list_imports.py --write: x\n"
                                           "scripts/ci/harness_values.py\n# END GENERATED\n")
        self.write("scripts/ci/aa.py", "")
        self.write("scripts/ci/harness.py", "import harness_values\n")
        self.write("scripts/ci/harness_values.py", '"""Prose naming scripts/ci/far.py."""\n')
        self.write("scripts/ci/far.py", "")
        self.write("scripts/ci/block_only.py", "")
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        self.assertIn("scripts/ci/harness_values.py", block, "the hand entry's import is followed")
        self.assertNotIn("scripts/ci/far.py", block)
        self.assertEqual(cp.named("a\n# BEGIN GENERATED by y\nscripts/ci/block_only.py\n# END GENERATED\nscripts/ci/b.sh\n")[0],
                         ["scripts/ci/b.sh"])

    def test_a_path_only_a_comment_docstring_or_description_names_stays_out_and_an_imported_or_run_one_stays_in(self):
        """2026-12-12: prose named telemetry (ci_trends.py in job-telemetry's description, main.yml in a test's docstring),
        so an unrelated change started a convergence run. A python tool's code strings and imports are its read sites."""
        self.write(".github/actions/setup/action.yml",
                   "description: >-\n  Reports via scripts/ci/in_description.sh.\nruns:\n  steps:\n    - run: python3 scripts/ci/tool.py\n")
        self.write("scripts/ci/tool.py", '#!/usr/bin/env python3\n"""Hints at scripts/ci/in_docstring.sh."""\nimport tool_import\n'
                   '# scripts/ci/in_comment.sh\nHINT = f"see scripts/ci/in_message.sh"\nSAID = "see scripts/ci/in_sentence.sh"\n'
                   'RUN = ["python3 scripts/ci/in_code.py"]\nSIBLING = "sibling.sh"\n')
        self.write("scripts/ci/tool_import.py", 'LATER = "scripts/ci/from_import.sh"\n')
        for f in ("in_description.sh", "in_docstring.sh", "in_comment.sh", "in_message.sh", "in_sentence.sh", "in_code.py",
                  "sibling.sh", "from_import.sh"):
            self.write("scripts/ci/" + f, "")
        cp.main(["--root", self.root, "--write"])
        block = cp.split(self.read())[1]
        for out in ("in_description.sh", "in_docstring.sh", "in_comment.sh", "in_message.sh", "in_sentence.sh"):
            self.assertNotIn("scripts/ci/" + out, block)
        for kept in ("tool_import.py", "in_code.py", "sibling.sh", "from_import.sh"):
            self.assertIn("scripts/ci/" + kept, block)

    def test_a_stale_block_fails_the_check(self):
        cp.main(["--root", self.root, "--write"])
        self.write(".github/actions/setup/action.yml", "runs:\n  steps:\n    - run: scripts/ci/commented.sh\n")
        self.assertEqual(cp.main(["--root", self.root, "--check"]), 1)


class Uncovered(unittest.TestCase):
    def test_a_path_a_hand_entry_names_or_a_directory_wildcard_covers_is_left_out_and_comments_are_no_entry(self):
        paths = {"scripts/ci/b.py", "scripts/ci/a.py", "worker/x.scala", "docs/y.md"}
        hand = ["# docs/y.md", "", "worker/**", " scripts/ci/b.py "]
        self.assertEqual(cp.uncovered(paths, hand), ["docs/y.md", "scripts/ci/a.py"])


class PlainCandidatesTest(unittest.TestCase):
    def test_references_become_candidates_then_the_names_beside_the_file(self) -> None:
        found = cp.plain_candidates(["scripts/ci/x.sh"], "a.yml", "")
        self.assertEqual(list(cp.candidates("scripts/ci/x.sh")), found)


if __name__ == "__main__":
    unittest.main()
