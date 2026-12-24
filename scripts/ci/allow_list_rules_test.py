"""scripts/ci/allow_list_rules.py over an in-memory git history (tool_git.InMemoryGitRepo) and a table of drift slices: what an
allow-list or baseline commit may add, judged from the files at each revision -- no git, no process (commit_rules_test.py
is the black-box).
Run: python3 scripts/ci/allow_list_rules_test.py"""
from __future__ import annotations

import gzip
import os
import sys
import unittest
from typing import Any, Dict, List, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import allow_list_rules as rules  # noqa: E402
from commit_facts import Commit  # noqa: E402
from tool_git import Git, InMemoryGitRepo  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

LIST = rules.DRIFT_LISTS[0]
HEAD = "country\tvenue\trawTitle\treason\n"
ROW = "pl\tKino\tFILM\tTEMPORARY owner: me; remove when fixed; why\n"
OLD_ROW = "pl\tKino\tFILM\told\n"


class TableSlices:
    """rules.Slices over `{rev: {path: document}}`."""

    def __init__(self, documents: Dict[str, Dict[str, Dict[str, Any]]]) -> None:
        self.documents = documents

    def paths(self, rev: str) -> List[str]:
        return sorted(self.documents.get(rev, {}))

    def document(self, rev: str, path: str) -> Optional[Dict[str, Any]]:
        return self.documents.get(rev, {}).get(path)


class ShownRunner(RecordingRunner):
    """A runner answering every `git show` with the given stdout (bytes) and status."""

    def __init__(self, code: int, stdout: bytes) -> None:
        super().__init__()
        self.code, self.stdout = code, stdout

    def captured(self, command: Command) -> Captured:
        return Captured(self.code, self.stdout.decode(errors="replace"), "", self.stdout)


def commit_of(repo: InMemoryGitRepo, sha: str, trailers: Optional[Dict[str, List[str]]] = None) -> Commit:
    return Commit(sha, "subject", trailers or {}, set(repo.changed_in(sha)), "")


class AllowListHistory(unittest.TestCase):
    def setUp(self) -> None:
        self.repo = InMemoryGitRepo()
        self.root = self.repo.commit({"README": "x"}, "root")

    def evidence(self, documents: Optional[Dict[str, Dict[str, Dict[str, Any]]]] = None) -> rules.Evidence:
        return rules.Evidence(self.repo, TableSlices(documents or {}))

    def test_a_root_commit_has_no_earlier_revisions(self) -> None:
        self.assertEqual([], rules.before(self.evidence(), self.root, LIST))

    def test_the_earlier_revisions_of_a_path_are_those_before_the_commit_that_touched_it(self) -> None:
        first = self.repo.commit({LIST: HEAD + OLD_ROW}, "list born")
        self.repo.commit({"other": "y"}, "unrelated")
        second = self.repo.commit({LIST: HEAD}, "row struck")
        self.assertEqual([first], rules.before(self.evidence(), second, LIST))
        self.assertFalse(rules.existed_before(first, LIST, self.evidence()))
        self.assertTrue(rules.existed_before(second, LIST, self.evidence()))

    def test_a_known_listing_is_every_row_an_earlier_revision_held_and_every_slice_listing(self) -> None:
        self.repo.commit({LIST: HEAD + OLD_ROW}, "list born")
        head = self.repo.commit({LIST: HEAD}, "row struck")
        slice_path = rules.SLICES + "a/slice.json.gz"
        documents = {head: {slice_path: {"country": "de", "seeds": ["N\x00V\x00x\x00T", "S\x00W\x00U"]}}}
        known = rules.known(head, self.evidence(documents))
        self.assertEqual({("pl", "Kino", "FILM"), ("de", "V", "T"), ("de", "W", "U")}, known)
        self.assertEqual({("pl", "Kino", "FILM")}, rules.known(head, self.evidence(documents), slices_too=False))

    def test_a_slice_seed_names_its_venue_and_title_or_nothing_when_it_is_short(self) -> None:
        doc = {"country": "de"}
        self.assertEqual([("de", "V", "T"), ("de", "W", "U"), ("de", "X", ""), ("de", "", "")],
                         [rules.slice_listing(doc, seed) for seed in ("N\x00V\x00x\x00T", "P\x00W\x00U\x00", "N\x00X", "")])

    def test_a_slice_document_that_cannot_be_read_is_skipped(self) -> None:
        head = self.repo.commit({"x": "y"}, "head")
        documents: Dict[str, Dict[str, Dict[str, Any]]] = {head: {rules.SLICES + "a/slice.json.gz": {"country": "de", "seeds": []}}}
        ev = rules.Evidence(self.repo, TableSlices(documents))
        self.assertEqual(set(), rules.slice_listings(head, ev))
        self.assertEqual(set(), rules.slice_listings(self.root, ev))

    def test_git_slices_read_a_gzipped_document_from_the_parent_revision(self) -> None:
        runner = ShownRunner(0, gzip.compress(b'{"rows": 2}'))
        self.assertEqual({"rows": 2}, rules.GitSlices(Git(runner, {}, ".")).document("abc", "s.json.gz"))
        self.assertIn("abc^:s.json.gz", runner.commands[0].argv)

    def test_git_slices_read_a_missing_or_corrupt_document_as_none(self) -> None:
        self.assertIsNone(rules.GitSlices(Git(ShownRunner(128, b""), {}, ".")).document("abc", "s.json.gz"))
        self.assertIsNone(rules.GitSlices(Git(ShownRunner(0, b"not gzip"), {}, ".")).document("abc", "s.json.gz"))

    def test_the_gate_paths_leave_out_the_lists_and_add_the_convergence_rows(self) -> None:
        sha = self.repo.commit({rules.GATE_PATHS: f"# gate\nscripts/a.sh\n{LIST}\n{rules.BACKLOG}\n"}, "gate")
        self.assertEqual({"scripts/a.sh"} | set(rules.WORKFLOW_ROWS), rules.check_paths(sha, self.evidence()))

    def test_a_list_row_added_after_a_checks_birth_is_refused_and_a_removed_one_is_not(self) -> None:
        self.repo.commit({LIST: HEAD + OLD_ROW}, "born")
        grew = self.repo.commit({LIST: HEAD + OLD_ROW + ROW}, "grew")
        shrank = self.repo.commit({LIST: HEAD}, "shrank")
        ev = self.evidence()
        self.assertEqual(1, len(rules.list_refusals(commit_of(self.repo, grew), LIST, ev)))
        self.assertIn("only shrinks", rules.list_refusals(commit_of(self.repo, grew), LIST, ev)[0])
        self.assertEqual([], rules.list_refusals(commit_of(self.repo, shrank), LIST, ev))

    def test_a_baseline_is_created_once(self) -> None:
        created = self.repo.commit({rules.BACKLOG: HEAD + OLD_ROW}, "baseline born")
        grew = self.repo.commit({rules.BACKLOG: HEAD + OLD_ROW + ROW}, "baseline grew")
        ev = self.evidence()
        self.assertEqual([], rules.baseline_refusals(commit_of(self.repo, created), rules.BACKLOG, ["r"], set(), ev))
        refused = rules.baseline_refusals(commit_of(self.repo, grew), rules.BACKLOG, [ROW.strip()], {OLD_ROW.strip()}, ev)
        self.assertIn("only shrinks", refused[0])

    def test_the_registered_lists_are_judged_in_the_order_given_and_only_when_changed(self) -> None:
        self.repo.commit({LIST: HEAD + OLD_ROW}, "born")
        grew = self.repo.commit({LIST: HEAD + OLD_ROW + ROW}, "grew")
        c = commit_of(self.repo, grew)
        opts = {"lists": ["elsewhere.tsv", LIST], "evidence": self.evidence()}
        self.assertEqual(1, len(rules.allow_lists(c, opts)))
        self.assertEqual([], rules.allow_lists(c, {**opts, "lists": ["elsewhere.tsv"]}))


if __name__ == "__main__":
    unittest.main()
