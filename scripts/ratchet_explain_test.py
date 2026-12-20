#!/usr/bin/env python3
"""Tests for scripts/ratchet-explain: why a Scala ratchet row counts, read from the measures' own --out files -- a mixed
method's sites, decisions and dispatch; a chain's reads and frames; the collaborators, data types and references a
coupling row counts, each with its verdict; the frozen row and the exception covering the key; the measure run, or read
from --from."""
import io
import os
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from typing import Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import ratchet_explain as tool  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

KEY = "worker/src/main/scala/a/Sweep.scala:Sweep.run"
EXPLAIN = "\n".join([
    f"mixed\t{KEY}\tsite\tworker/src/main/scala/a/Sweep.scala:12\ta.Store#find -> com.mongodb.X#find\t",
    f"mixed\t{KEY}\tsite\tworker/src/main/scala/a/Sweep.scala:15\ta.Arm#arm -> a.Arm#arm$$anonfun$1 -> java.time.Clock#instant\tthrough",
    f"mixed\t{KEY}\tdecision\tworker/src/main/scala/a/Sweep.scala:13\tif",
    f"mixed\t{KEY}\tdecision\tworker/src/main/scala/a/Sweep.scala:14\tcase",
    f"mixed\t{KEY}\tdecision\tworker/src/main/scala/a/Sweep.scala:14\tcase",
    f"mixed\t{KEY}\tdispatch\tworker/src/main/scala/a/Sweep.scala:14-16\t-2\tdecide",
    "clock-reads\tweb/x/C.scala:C.event\tread\tweb/x/B.scala:23\tweb/x/B.scala:B.recorded\tjava.time.Clock#millis\ta.Up#ok -> java.time.Clock#millis\t",
    "clock-reads\tweb/x/C.scala:C.event\tread\tweb/x/C.scala:9\tweb/x/C.scala:C.event\tjava.time.Clock#instant\tjava.time.Clock#instant\tbody",
    "repeat-reads\tw/R.scala:R.load\tread\tw/R.scala:3\tw/R.scala:R.load\ta.Repo#find\ta.Repo#find -> com.mongodb.X#find\t",
    "repeat-reads\tw/R.scala:R.load\tread\tw/R.scala:5\tw/R.scala:R.load\ta.Repo#find\ta.Repo#find -> com.mongodb.X#find\t",
    "repeat-reads\tw/R.scala:R.load\tread\tw/R.scala:7\tw/R.scala:R.helper\ta.Other#get\ta.Other#get -> java.nio.file.Files#readAllBytes\t",
    "construction-io\tw/B.scala:Boot$\tsite\tw/B.scala:4\ta.Boot$#<clinit>\tjava.lang.System#getenv",
    "construction-io\tw/B.scala:Boot$\tsite\tw/B.scala:6\ta.Boot$#<clinit>\ta.Boot$#load -> java.nio.file.Files#readAllBytes",
]) + "\n"
MIXED_BASELINE = "# header\nlimit\tmixed\t0\nlimit\tclock-reads\t1\nmixed\tother:X.y\t4\n"
MIXED_EXCEPTIONS = f"# kind\tkey\tadded\twhy\tlimit\nmixed\t{KEY}\t2026-12-09\tsweep: the store's answer decides the next page\t3\n"
COUPLING_FILES = {
    "fanouts.tsv": "a.Client\t3\ta.Fetch,a.Shape,a.Parse\nb.Small\t1\ta.Fetch\n",
    "shapes.tsv": "datafanout\ta.Client\t2\ta.Row,a.Shape\nlogic-fanout\ta.Client\t3\ta.Fetch,a.Shape,a.Parse\n",
    "edges.tsv": "a->a\ta.Client->a.Fetch\na->b\ta.Client->b.Small\na->b\ta.Bag->b.Small\na->c\ta.Bag->c.Other\n",
    "collaborators.tsv": "a.Bag\tdata\t\na.Client\tcollaborator\teffect: calls java.net.http.HttpClient#send\n"
                         "a.Fetch\tcollaborator\teffect: calls java.net.http.HttpClient#send\na.Parse\tdata\t\n"
                         "a.Parse$\tcollaborator\tdata type with logic: 6 methods, total cognitive 12\na.Row\tdata\t\n"
                         "a.Shape\tdata\t\nb.Small\tcollaborator\tholds state\nc.Other\tdata\t\n",
}
COUPLING_BASELINE = "limit\tfanout\t9\nfanout\ta.Client\t11\nce\ta\t5\n"
COUPLING_EXEMPTIONS = "# kind\tkey\tadded\twhy\tlimit\nregistry\ta.*Client\t2026-11-18\tregistry: one entry a source\texempt\n"


def explained(kind: str, key: str, files: Dict[str, str], baseline: str = "", exceptions: str = ""):
    return tool.explain(tool.Request(kind, key, "/from"), files, baseline, exceptions)


class Reading(unittest.TestCase):
    def test_a_mixed_method_lists_its_sites_its_decisions_and_the_dispatch_left_out(self) -> None:
        code, lines = explained("mixed", KEY, {"explain.tsv": EXPLAIN}, MIXED_BASELINE, MIXED_EXCEPTIONS)
        self.assertEqual(0, code)
        self.assertEqual([
            f"mixed {KEY}: 2 counted decisions (1 + 3 decisions - 2 dispatched)",
            "  effect sites (2):",
            "    worker/src/main/scala/a/Sweep.scala:12  a.Store#find -> com.mongodb.X#find",
            "    worker/src/main/scala/a/Sweep.scala:15  a.Arm#arm -> a.Arm#arm$$anonfun$1 -> java.time.Clock#instant  [task: through]",
            "  decisions (3):",
            "    worker/src/main/scala/a/Sweep.scala:13  if",
            "    worker/src/main/scala/a/Sweep.scala:14  case",
            "    worker/src/main/scala/a/Sweep.scala:14  case",
            "  left out of the count (a straight dispatch on a pure decision's result):",
            "    worker/src/main/scala/a/Sweep.scala:14-16  -2 on decide",
            "limit: 0",
            "baseline: no row",
            f"exception: mixed {KEY} (2026-12-09) limit 3: sweep: the store's answer decides the next page",
        ], lines)

    def test_a_clock_chain_lists_each_read_with_the_frame_making_it(self) -> None:
        _, lines = explained("clock-reads", "C.event", {"explain.tsv": EXPLAIN}, MIXED_BASELINE)
        self.assertEqual([
            "clock-reads web/x/C.scala:C.event: 2 reads in its call chain",
            "  the wall clock (2):",
            "    web/x/B.scala:23  in web/x/B.scala:B.recorded\n      a.Up#ok -> java.time.Clock#millis",
            "    web/x/C.scala:9  in web/x/C.scala:C.event  [task: body]\n      java.time.Clock#instant",
            "limit: 1", "baseline: no row", "exception: none"], lines)

    def test_a_repeated_read_groups_its_reads_by_the_entry_they_read(self) -> None:
        _, lines = explained("repeat-reads", "R.load", {"explain.tsv": EXPLAIN})
        self.assertEqual(["repeat-reads w/R.scala:R.load: 3 reads in its call chain", "  a.Repo#find (2):"], lines[:2])
        self.assertEqual("  a.Other#get (1):", lines[4])

    def test_a_safety_row_lists_each_instance_it_counts(self) -> None:
        found = ("partial-call\tcommon/a/Codec.scala\tfinding\tcommon/a/Codec.scala:12\t.get\n"
                 "partial-call\tcommon/a/Codec.scala\tfinding\tcommon/a/Codec.scala:30\tnull\n")
        code, lines = explained("partial-call", "Codec.scala", {"explain.tsv": found}, "limit\tpartial-call\t0\npartial-call\tcommon/a/Codec.scala\t2\n")
        self.assertEqual(0, code)
        self.assertEqual(["partial-call common/a/Codec.scala: 2 counted", "    common/a/Codec.scala:12  .get",
                          "    common/a/Codec.scala:30  null", "limit: 0", "baseline: 2 (frozen)", "exception: none"], lines)

    def test_a_string_id_row_lists_each_id_it_counts(self) -> None:
        found = "string-id\tworker/a/Card.scala\tfinding\tworker/a/Card.scala:7\tfilmId: String\n"
        code, lines = explained("string-id", "Card.scala", {"explain.tsv": found}, "limit\tstring-id\t0\nstring-id\tworker/a/Card.scala\t1\n")
        self.assertEqual(0, code)
        self.assertEqual(["string-id worker/a/Card.scala: 1 counted", "    worker/a/Card.scala:7  filmId: String",
                          "limit: 0", "baseline: 1 (frozen)", "exception: none"], lines)

    def test_a_port_row_lists_each_link_it_counts(self) -> None:
        found = "port-bare-impl\tworker/a/CardSpec.scala\tfinding\tworker/a/CardSpec.scala:9\tan anonymous instance extends HttpFetch, not ForwardingHttpFetch\n"
        code, lines = explained("port-bare-impl", "CardSpec.scala", {"explain.tsv": found},
                                "limit\tport-bare-impl\t0\nport-bare-impl\tworker/a/CardSpec.scala\t1\n")
        self.assertEqual(0, code)
        self.assertEqual(["port-bare-impl worker/a/CardSpec.scala: 1 counted",
                          "    worker/a/CardSpec.scala:9  an anonymous instance extends HttpFetch, not ForwardingHttpFetch",
                          "limit: 0", "baseline: 1 (frozen)", "exception: none"], lines)

    def test_a_construction_lists_each_site_its_body_reaches_io_from(self) -> None:
        code, lines = explained("construction-io", "Boot$", {"explain.tsv": EXPLAIN}, "limit\tconstruction-io\t0\nconstruction-io\tw/B.scala:Boot$\t2\n")
        self.assertEqual(0, code)
        self.assertEqual([
            "construction-io w/B.scala:Boot$: 2 sites reach IO while it is built",
            "    w/B.scala:4  in a.Boot$#<clinit>\n      java.lang.System#getenv",
            "    w/B.scala:6  in a.Boot$#<clinit>\n      a.Boot$#load -> java.nio.file.Files#readAllBytes",
            "limit: 0", "baseline: 2 (frozen)", "exception: none"], lines)

    def test_a_family_names_its_dominant_component_and_top_members_first(self) -> None:
        rows = "\n".join([
            "family\tt.Fetch\tscore\tt/Fetch.scala:3\t14: smell 14 over 10 judged of 40 members",
            "family\tt.Fetch\tmember\tt/A.scala:1\tA (production)",
            "family\tt.Fetch\tdominant\tt/Fetch.scala:3\tconcepts: 4 helpers repeated across members (overloaded x3)",
            "family\tt.Fetch\tcontributor\tt/A.scala:1\tA (production): 6 points",
        ]) + "\n"
        code, lines = explained("family", "t.Fetch", {"explain.tsv": rows}, "limit\tfamily\t10\nfamily\tt.Fetch\t14\n")
        self.assertEqual(0, code)
        self.assertEqual([
            "family t.Fetch: score 14: smell 14 over 10 judged of 40 members",
            "  dominant component (1):", "    t/Fetch.scala:3  concepts: 4 helpers repeated across members (overloaded x3)",
            "  top contributing members (1):", "    t/A.scala:1  A (production): 6 points",
            "  members (1):", "    t/A.scala:1  A (production)"], lines[:7])

    def test_a_key_that_is_no_row_names_the_candidates_and_exits_1(self) -> None:
        code, lines = explained("mixed", "Sweep", {"explain.tsv": EXPLAIN + f"mixed\t{KEY}2\tdecision\tx:1\tif\n"})
        self.assertEqual(1, code)
        self.assertEqual(["Sweep is no mixed row in this measurement: did you mean", f"  {KEY}", f"  {KEY}2"], lines[:3])
        self.assertEqual(1, explained("clock-reads", "Nothing", {"explain.tsv": EXPLAIN})[0])

    def test_a_fanout_lists_each_collaborator_with_its_verdict_and_a_data_types_nested_collaborator(self) -> None:
        code, lines = explained("fanout", "Client", COUPLING_FILES, COUPLING_BASELINE, COUPLING_EXEMPTIONS)
        self.assertEqual(0, code)
        self.assertEqual([
            "fanout a.Client: collaborators counted: 3",
            "  a.Fetch  collaborator: effect: calls java.net.http.HttpClient#send",
            "  a.Parse  data\n      nested collaborator a.Parse$: data type with logic: 6 methods, total cognitive 12",
            "  a.Shape  data",
            "limit: 9", "baseline: 11 (frozen)",
            "exception: registry a.*Client (2026-11-18) limit exempt: registry: one entry a source"], lines)

    def test_a_datafanout_lists_the_data_types_a_databag_the_types_referenced(self) -> None:
        self.assertEqual(["datafanout a.Client: data types counted: 2", "  a.Row  data", "  a.Shape  data"],
                         explained("datafanout", "a.Client", COUPLING_FILES)[1][:3])
        self.assertEqual(["databag a.Bag: types referenced: 2", "  b.Small  collaborator: holds state", "  c.Other  data"],
                         explained("databag", "a.Bag", COUPLING_FILES)[1][:3])
        self.assertEqual(1, explained("databag", "a.Client", COUPLING_FILES)[0], "a collaborator is no bag")

    def test_a_packages_ce_lists_its_outside_packages_with_the_references_behind_each(self) -> None:
        self.assertEqual(["ce a: 2 outside packages", "  b (2 references): a.Client->b.Small, a.Bag->b.Small",
                          "  c (1 references): a.Bag->c.Other", "limit: (none in the baseline)", "baseline: 5 (frozen)"],
                         explained("ce", "a", COUPLING_FILES, COUPLING_BASELINE)[1][:5])


class Command(unittest.TestCase):
    def test_the_command_line(self) -> None:
        self.assertEqual(tool.Request("mixed", "A.b", ""), tool.request(["mixed", "A.b"]))
        self.assertEqual(tool.Request("ce", "a", "/o"), tool.request(["ce", "--from", "/o", "a"]))
        self.assertIsNone(tool.request(["--help"]))
        for wrong in (["mixed"], ["cyclomatic", "A.b"], ["mixed", "A.b", "--from"], ["mixed", ""]):
            with self.assertRaises(tool.Usage, msg=str(wrong)):
                tool.request(wrong)
        self.assertEqual("quality", tool.Request("repeat-reads", "k", "").measure)
        self.assertEqual("coupling", tool.Request("databag", "k", "").measure)


class Measuring:
    """A runner standing in for scripts/quality-report / coupling-report: it writes the files a run leaves in --out."""

    def __init__(self, files: Files, written: Dict[str, str], code: int = 1) -> None:
        self.files, self.written, self.code, self.calls = files, written, code, []  # type: ignore[var-annotated]

    def run(self, command: tool_process.Command) -> int:
        raise AssertionError("the measure's output is captured, never streamed")

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.calls.append(list(command.argv))
        out = list(command.argv)[list(command.argv).index("--out") + 1]
        for name, text in self.written.items():
            self.files.write_text(os.path.join(out, name), text)
        return tool_process.Captured(self.code, "# report", "")


class Running(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory(base=tool.ROOT)
        self.files.write_text("test/resources/scala-mixed-exceptions.tsv", MIXED_EXCEPTIONS)

    def ran(self, request: tool.Request, runner: Measuring):
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = tool.run(request, self.files, runner, {})
        return code, out.getvalue(), err.getvalue()

    def test_the_measure_runs_in_a_scratch_directory_its_verdict_exit_no_failure(self) -> None:
        runner = Measuring(self.files, {"explain.tsv": EXPLAIN})
        code, out, _ = self.ran(tool.Request("mixed", "Sweep.run", ""), runner)
        self.assertEqual(0, code)
        self.assertEqual(os.path.join(tool.ROOT, "scripts", "quality-report"), runner.calls[0][0])
        self.assertIn("exception: mixed", out)
        self.assertEqual([], self.files.list("/scratch"), "the scratch directory is removed")

    def test_a_construction_is_held_to_its_own_baseline(self) -> None:
        self.files.write_text("test/resources/scala-construction-baseline.tsv", "construction-io\tw/B.scala:Boot$\t2\n")
        code, out, _ = self.ran(tool.Request("construction-io", "Boot$", ""), Measuring(self.files, {"explain.tsv": EXPLAIN}))
        self.assertEqual(0, code)
        self.assertIn("baseline: 2 (frozen)", out)

    def test_a_python_or_js_family_runs_the_family_report_and_reads_its_own_tables(self) -> None:
        key = "scripts/lib/tool_process.py:Runner"
        self.files.write_text("test/resources/py-quality-baseline.tsv", f"limit\tfamily\t20\nfamily\t{key}\t30\n")
        self.files.write_text("test/resources/family-exceptions.tsv", "")
        explain = f"family\t{key}\tscore\t{key.replace(':Runner', ':69')}\t30: smell 6\n"
        runner = Measuring(self.files, {"explain.tsv": explain}, code=0)
        code, out, _ = self.ran(tool.Request("family", key, ""), runner)
        self.assertEqual(0, code, out)
        self.assertEqual([os.path.join(tool.ROOT, "scripts", "family-report"), "--language", "py"],
                         [runner.calls[0][0]] + runner.calls[0][3:])
        self.assertIn("baseline: 30 (frozen)", out)
        self.assertEqual(("js", "scala"), (tool.family_language("family", "infra/x/src/a.ts:Api"),
                                           tool.family_language("family", "tools.HttpFetch")))

    def test_a_failed_measure_or_a_missing_file_is_exit_2(self) -> None:
        code, _, err = self.ran(tool.Request("fanout", "a.Client", ""), Measuring(self.files, {}, code=2))
        self.assertEqual(2, code)
        self.assertIn("scripts/coupling-report failed (2)", err)
        code, _, err = self.ran(tool.Request("fanout", "a.Client", ""), Measuring(self.files, {"fanouts.tsv": ""}, code=0))
        self.assertEqual(2, code)
        self.assertIn("holds no shapes.tsv, edges.tsv, collaborators.tsv", err)

    def test_from_reads_an_earlier_out_and_runs_nothing(self) -> None:
        for name, text in COUPLING_FILES.items():
            self.files.write_text(f"/kept/{name}", text)
        runner = Measuring(self.files, {})
        code, out, _ = self.ran(tool.Request("fanout", "a.Client", "/kept"), runner)
        self.assertEqual((0, []), (code, runner.calls))
        self.assertTrue(out.startswith("fanout a.Client: collaborators counted: 3\n"))


if __name__ == "__main__":
    unittest.main()
