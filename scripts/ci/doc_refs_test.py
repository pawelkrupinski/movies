#!/usr/bin/env python3
"""doc_refs.py: a living doc naming a missing script fails, a history doc does not, an sbt task name, a glob, an elision and
an absolute path do not, an allowlisted pair does not, a directory of a tracked file exists, an allow row without a why is
refused, a CLAUDE.md past its size limit is refused, and the tool run on a real git checkout answers by its exit code."""

from __future__ import annotations

import os
import subprocess
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import doc_refs as refs  # noqa: E402
from harness import cli_harness  # noqa: E402

TRACKED = ["scripts/real-tool", "docs/landing-process.md", "test/resources/a.tsv"]


def found(docs: "dict[str, str]", allowed: "set[tuple[str, str]] | None" = None) -> "list[str]":
    return [f"{f.doc}:{f.line}:{f.path}" for f in refs.findings(docs, TRACKED, allowed or set())]


class Findings(unittest.TestCase):
    def test_a_living_doc_naming_a_missing_script_fails(self) -> None:
        self.assertEqual(["CLAUDE.md:2:scripts/gone-tool"], found({"CLAUDE.md": "x\nrun `scripts/gone-tool` now\n"}))

    def test_a_tracked_path_and_the_directory_of_one_pass(self) -> None:
        self.assertEqual([], found({"CLAUDE.md": "`scripts/real-tool` and `test/resources/` and `scripts`"}))

    def test_the_same_missing_path_in_a_history_doc_does_not(self) -> None:
        for doc in ("docs/identity-experiments/2026-10-06-x.md", "docs/agent-workflow-history.md", "docs/investigations/y.md"):
            self.assertEqual([], found({doc: "`scripts/gone-tool`"}), doc)

    def test_a_skill_and_a_design_doc_are_living(self) -> None:
        docs = {".claude/skills/s/SKILL.md": "`docs/gone.md`", "docs/design/d.md": "`infra/gone`"}
        self.assertEqual(2, len(found(docs)))

    def test_an_sbt_task_a_glob_an_elision_and_an_absolute_path_do_not(self) -> None:
        text = "`web/PageTest/test` `scripts/*.py` `scripts/.../x` `scripts/<tool>` `~/Desktop/claude docs/a.md` `docs/{a,b}.md`"
        self.assertEqual([], found({"CLAUDE.md": text}))

    def test_a_line_or_anchor_tail_is_cut_and_a_command_is_read_by_its_paths(self) -> None:
        self.assertEqual([], found({"CLAUDE.md": "`scripts/real-tool:12` `docs/landing-process.md#stage-5` `scripts/real-tool --check`"}))
        self.assertEqual(["CLAUDE.md:1:scripts/gone"], found({"CLAUDE.md": "`git mv scripts/real-tool scripts/gone`"}))

    def test_an_allowlisted_pair_passes_but_only_for_its_doc(self) -> None:
        allowed = {("CLAUDE.md", "scripts/gone-tool")}
        self.assertEqual([], found({"CLAUDE.md": "`scripts/gone-tool`"}, allowed))
        self.assertEqual(["docs/x.md:1:scripts/gone-tool"], found({"docs/x.md": "`scripts/gone-tool`"}, allowed))


class Size(unittest.TestCase):
    def test_a_claude_md_past_the_limit_is_refused_and_one_at_it_passes(self) -> None:
        self.assertEqual([], refs.oversized({"CLAUDE.md": "x" * refs.MAX_CLAUDE_MD}))
        self.assertEqual(1, len(refs.oversized({"CLAUDE.md": "x" * (refs.MAX_CLAUDE_MD + 1)})))

    def test_any_other_doc_may_be_longer(self) -> None:
        self.assertEqual([], refs.oversized({"docs/design-rules.md": "x" * (refs.MAX_CLAUDE_MD + 1)}))


class AllowRows(unittest.TestCase):
    def test_a_row_with_a_why_is_an_allowed_pair(self) -> None:
        pairs, complaints = refs.parse_allow("# c\n\nCLAUDE.md\tscripts/x\tthe retired tool a note names on purpose\n")
        self.assertEqual(({("CLAUDE.md", "scripts/x")}, []), (pairs, complaints))

    def test_a_row_with_no_real_why_is_a_complaint(self) -> None:
        pairs, complaints = refs.parse_allow("CLAUDE.md\tscripts/x\tTODO\nCLAUDE.md\tscripts/y\n")
        self.assertEqual((set(), 2), (pairs, len(complaints)))


class Checkout(cli_harness.ToolCase):
    def test_the_tool_exits_by_what_git_tracks(self) -> None:
        root = self.repo("repo", "-b", "main")
        os.makedirs(os.path.join(root, "scripts"))
        for name, text in (("CLAUDE.md", "`scripts/tool`\n"), ("scripts/tool", "x\n")):
            with open(os.path.join(root, name), "w", encoding="utf-8") as out:
                out.write(text)
        self.commit_tree(root, "a doc and its tool")

        def run() -> "subprocess.CompletedProcess[str]":
            return subprocess.run([sys.executable, "-B", os.path.join(HERE, "doc_refs.py"), "--root", root],
                                  capture_output=True, text=True, check=False)
        self.assertEqual(0, run().returncode)
        self.git(root, "rm", "-q", "-f", "scripts/tool")
        done = run()
        self.assertEqual(1, done.returncode)
        self.assertIn("CLAUDE.md:1: `scripts/tool` is not a tracked path", done.stdout)


if __name__ == "__main__":
    unittest.main()
