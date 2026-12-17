"""scripts/ci/convergence_forge.py's decisions over a table of reads (`Reads`): which statuses a commit has, which base the
source and main judged, how far a listing pages, what is Unproven -- no gh, no git, no process.
Run: python3 scripts/ci/convergence_forge_reads_test.py"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import unittest
from typing import Any, Dict, List, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import convergence_forge as forge  # noqa: E402
from convergence_forge import FactsDownload  # noqa: E402
from tool_process import Captured  # noqa: E402


class TableReads:
    """forge.Reads over tables: gh's answers by the api path, the files per revision, the first parents of a commit."""

    def __init__(self, api: Optional[Dict[str, Any]] = None, files: Optional[Dict[str, Dict[str, str]]] = None,
                 parents: Optional[Dict[str, List[str]]] = None, repo: str = "o/r", facts: Optional[FactsDownload] = None,
                 pin: str = "corpus-1 extra", fills: Optional[List[str]] = None) -> None:
        self.api = api or {}
        self.files = files or {}
        self.parents = parents or {}
        self.repo = repo
        self.facts = facts
        self.pin_line = pin
        self.fill_names = fills or []
        self.paths: List[str] = []

    def call(self, args: Sequence[str]) -> Captured:
        path = next(a for a in args if a.startswith("repos/"))
        self.paths.append(path)
        if path not in self.api:
            return Captured(1, "", "HTTP 404")
        answer = self.api[path]
        return Captured(0, answer if isinstance(answer, str) else json.dumps(answer), "")

    def repo_name(self) -> str:
        return self.repo

    def show(self, rev: str, path: str) -> str:
        return self.files[rev][path]

    def ls_tree(self, rev: str) -> str:
        return "".join(f"100644 blob {abs(hash(text)) % 10**6}\t{path}\n" for path, text in sorted(self.files[rev].items()))

    def rev_parse(self, rev: str) -> Optional[str]:
        return rev if rev in self.files else None

    def first_parents(self, sha: str, count: int) -> List[str]:
        return self.parents.get(sha, [])[:count]

    def facts_download(self, run_id: str) -> FactsDownload:
        assert self.facts is not None
        return self.facts

    def pin(self, code: str) -> str:
        return self.pin_line

    def fills(self, code: str, corpus: str) -> List[str]:
        if self.pin_line == "boom":
            raise subprocess.CalledProcessError(1, "bash")
        return self.fill_names


def status(id_: int, context: str, state: str, url: str = "https://x/actions/runs/7", description: str = "") -> Dict[str, Any]:
    return {"id": id_, "context": context, "state": state, "target_url": url, "description": description}


def statuses_path(sha: str, page: int = 1) -> str:
    return f"repos/o/r/commits/{sha}/statuses?limit=50&page={page}"


class ForgeDecisions(unittest.TestCase):
    def test_a_failed_gh_call_or_an_answer_that_is_no_json_is_unproven(self) -> None:
        with self.assertRaises(forge.Unproven) as missing:
            forge.gh("api", "repos/o/r/x", reads=TableReads())
        self.assertIn("HTTP 404", str(missing.exception))
        with self.assertRaises(forge.Unproven) as not_json:
            forge.gh("api", "repos/o/r/x", reads=TableReads({"repos/o/r/x": "<html>"}))
        self.assertIn("no JSON", str(not_json.exception))

    def test_no_repository_in_the_environment_is_unproven(self) -> None:
        with self.assertRaises(forge.Unproven):
            forge.repo(TableReads(repo=""))

    def test_statuses_are_listed_newest_first_read_once_and_paged_while_a_page_is_full(self) -> None:
        full = [status(i, "c", "success") for i in range(1, 51)]
        reads = TableReads({statuses_path("s", 1): full, statuses_path("s", 2): [status(99, "c", "failure")]})
        cache: forge.StatusCache = {}
        listed = forge.statuses("s", cache, reads)
        self.assertEqual(99, listed[0]["id"])
        self.assertEqual(51, len(listed))
        forge.statuses("s", cache, reads)
        self.assertEqual([statuses_path("s", 1), statuses_path("s", 2)], reads.paths)

    def test_the_source_base_is_the_base_its_run_judged_when_that_check_passed(self) -> None:
        run = {"id": 7, "run_number": 70}
        passed = status(5, "identity takes (pl)", "success", description="base abcdef1 vs head 123")
        reads = TableReads({statuses_path("h"): [passed]})
        self.assertEqual("abcdef1", forge.source_base("pl", "h", run, {}, reads))
        failed = TableReads({statuses_path("h"): [{**passed, "state": "failure"}]})
        self.assertIsNone(forge.source_base("pl", "h", run, {}, failed))
        self.assertIsNone(forge.source_base("de", "h", run, {}, reads))

    def test_the_main_base_is_the_newest_first_parent_whose_newest_takes_status_passed(self) -> None:
        reads = TableReads({statuses_path("c1"): [status(2, "identity takes (pl)", "failure"), status(1, "identity takes (pl)", "success")],
                            statuses_path("c2"): [status(3, "identity takes (pl)", "success")]},
                           parents={"head": ["c1", "c2"]})
        self.assertEqual("c2", forge.main_base("pl", "head", {}, reads))
        self.assertIsNone(forge.main_base("pl", "other", {}, reads))

    def test_a_takes_child_is_found_by_its_title_across_full_pages(self) -> None:
        path = "repos/o/r/actions/workflows/identity-takes.yml/runs?per_page=100&page={}"
        filler = [{"id": i, "display_title": "other"} for i in range(100)]
        reads = TableReads({path.format(1): {"workflow_runs": filler},
                            path.format(2): {"workflow_runs": [{"id": 555, "display_title": "Identity takes (convergence run 9)"}]}})
        self.assertEqual("555", forge.takes_child("9", reads))
        self.assertIsNone(forge.takes_child("8", reads))

    def test_a_run_with_no_facts_artifact_has_none_and_a_failed_download_is_unproven(self) -> None:
        none = FactsDownload(Captured(1, "", "no artifact matches"), None)
        self.assertIsNone(forge.run_facts("1", TableReads(facts=none)))
        with self.assertRaises(forge.Unproven):
            forge.run_facts("1", TableReads(facts=FactsDownload(Captured(1, "", "boom"), None)))
        self.assertEqual({"key": "k"}, forge.run_facts("1", TableReads(facts=FactsDownload(Captured(0, "", ""), '{"key": "k"}'))))
        self.assertIsNone(forge.run_facts("1", TableReads(facts=FactsDownload(Captured(0, "", ""), None))))

    def test_the_pair_is_the_pin_then_its_fills_sorted_and_unproven_without_a_pin_or_a_read(self) -> None:
        self.assertEqual("corpus-1 extra a b", forge.pair_of("pl", TableReads(fills=["b", "a"])))
        with self.assertRaises(forge.Unproven):
            forge.pair_of("pl", TableReads(pin=""))
        with self.assertRaises(forge.Unproven):
            forge.pair_of("pl", TableReads(pin="boom"))

    def test_the_same_tree_is_the_same_commit_or_the_same_key(self) -> None:
        paths = f"# listed\nscripts/**\n"
        files = {"a": {forge.PATHS_FILE: paths, "scripts/x": "1"}, "b": {forge.PATHS_FILE: paths, "scripts/x": "1"},
                 "c": {forge.PATHS_FILE: paths, "scripts/x": "2"}}
        reads = TableReads(files=files)
        self.assertTrue(forge.same_tree("a", "a", reads))
        self.assertTrue(forge.same_tree("a", "b", reads))
        self.assertFalse(forge.same_tree("a", "c", reads))
        self.assertFalse(forge.same_tree("a", "unknown", reads))
        self.assertFalse(forge.same_tree(None, "a", reads))

    def test_copy_statuses_posts_the_sources_newest_status_per_context_onto_the_commit(self) -> None:
        run = {"id": 7, "run_number": 70, "head_sha": "src"}
        posted: List[Sequence[str]] = []

        class Recording(TableReads):
            def call(self, args: Sequence[str]) -> Captured:
                if "POST" in args:
                    posted.append(args)
                    return Captured(0, "", "")
                return super().call(args)

        reads = Recording({statuses_path("src"): [status(2, "a", "success"), status(1, "a", "failure"),
                                                  status(3, "b", "failure", url="https://x/actions/runs/99")]})
        forge.copy_statuses(run, "dst", reads)
        self.assertEqual(1, len(posted))
        self.assertIn("repos/o/r/statuses/dst", posted[0])
        self.assertIn("state=success", posted[0])


if __name__ == "__main__":
    unittest.main()
