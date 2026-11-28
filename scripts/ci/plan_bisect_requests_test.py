"""plan_bisect_requests.py's cases, on an in-memory disk and a scripted gh."""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Dict, List, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import plan_bisect_requests as pbr  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"GH_REPO": "o/r", "RUN": "55", "SUITE": "Convergence"}
PL = {"country": "pl", "code": "pl", "pair": "a"}
DE = {"country": "de", "code": "de", "pair": "b"}


def record(name: str = "Convergence", branch: str = "main") -> str:
    return json.dumps({"name": name, "head_branch": branch, "head_sha": "abc", "html_url": "https://run/55"})


class Plan:
    def __init__(self, files_written: Dict[str, str], api: Tuple[int, str], download: Tuple[int, str] = (0, "present\n")) -> None:
        self.files, self.api, self.download = Files.in_memory(), api, download
        for path, text in files_written.items():
            self.files.write_text(path, text)
        self.calls: List[Sequence[str]] = []
        self.said: List[str] = []

    def run(self) -> List[str]:
        def process(argv: Sequence[str]) -> Tuple[int, str]:
            self.calls.append(argv)
            return self.api if argv[0] == "gh" else self.download
        return pbr.plan(ENV, process, self.files, self.said.append)


class PlanTest(unittest.TestCase):
    def test_a_run_of_another_suite_fails_the_step(self) -> None:
        plan = Plan({}, (0, record(name="Main")))
        with self.assertRaises(SystemExit):
            plan.run()
        self.assertEqual(["::error::run 55 is a 'Main' run, not 'Convergence'"], plan.said)

    def test_an_unreadable_run_fails_the_step(self) -> None:
        with self.assertRaises(SystemExit):
            Plan({}, (1, "")).run()

    def test_a_run_on_another_branch_has_nothing_to_bisect(self) -> None:
        plan = Plan({}, (0, record(branch="feature")))
        self.assertEqual(["head-sha=abc", "red-run=https://run/55", "requests=[]", "countries=[]", "by-country={}"], plan.run())
        self.assertEqual(1, len(plan.calls))

    def test_requests_are_read_from_every_json_file_of_the_artifact(self) -> None:
        plan = Plan({"/work/requests/bisect-request-pl/r.json": json.dumps(PL) + "\n",
                     "/work/requests/bisect-request-de/r.json": json.dumps(DE), "/work/requests/other.txt": "x"},
                    (0, record()))
        lines = plan.run()
        self.assertEqual("requests=" + json.dumps([DE, PL], separators=(",", ":")), lines[2])
        self.assertEqual(["head-sha=abc", "red-run=https://run/55"], lines[:2])
        self.assertEqual('countries=["de","pl"]', lines[3])
        self.assertEqual("by-country=" + json.dumps({"de": DE, "pl": PL}, separators=(",", ":")), lines[4])
        self.assertEqual(["bisect requests artifact: present"], plan.said[:1])
        self.assertEqual(["run", "download", "55", "--pattern", "bisect-request-*", "--dir", "requests"], list(plan.calls[1][1:]))

    def test_a_red_leg_that_filed_no_request_gives_empty_outputs(self) -> None:
        lines = Plan({}, (0, record()), download=(0, "absent\n")).run()
        self.assertEqual(["requests=[]", "countries=[]", "by-country={}"], lines[2:])

    def test_a_failed_download_fails_the_step(self) -> None:
        with self.assertRaises(SystemExit):
            Plan({}, (0, record()), download=(1, "")).run()

    def test_two_requests_of_one_country_keep_the_later_one_by_country(self) -> None:
        later = {**PL, "pair": "z"}
        self.assertEqual("by-country=" + json.dumps({"pl": later}, separators=(",", ":")), pbr.outputs_for([PL, later])[2])

    def test_several_documents_in_one_file_are_all_read(self) -> None:
        files = Files.in_memory()
        files.write_text("/work/requests/x.json", json.dumps(PL) + "\n" + json.dumps(DE) + "\n")
        self.assertEqual([PL, DE], pbr.request_objects(files))


if __name__ == "__main__":
    unittest.main()
