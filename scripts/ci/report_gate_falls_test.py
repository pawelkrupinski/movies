#!/usr/bin/env python3
"""report_gate_falls.py: the weekly run records its own falls, so the library's gate fails on rises only (Code reports 52976613528
went red on 29 unrecorded falls beside its 3 rises). Black-box over a scratch checkout: the tool, then the library's own `check`."""
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, List, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
TOOL = os.path.join(HERE, "report_gate_falls.py")
LIBRARY = os.path.join(ROOT, "vendor", "ratchets", "python")
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import report_gate_falls  # noqa: E402
from harness import cli_harness  # noqa: E402

REGISTRY = "setting\tuncovered-reports\treports/*.info\nsetting\tuncovered-baseline\tbaseline.tsv\n"


def lcov(counts: Dict[str, Tuple[int, int]]) -> str:
    """An lcov report: each file with (uncovered, covered) lines."""
    return "".join(f"SF:{path}\n" + "".join(f"DA:{n},0\n" for n in range(1, uncovered + 1))
                   + "".join(f"DA:{n},1\n" for n in range(uncovered + 1, uncovered + covered + 1)) + "end_of_record\n"
                   for path, (uncovered, covered) in counts.items())


class Checkout:
    def __init__(self, case: unittest.TestCase, sources: List[str], baseline: Dict[str, int], report: Dict[str, Tuple[int, int]]) -> None:
        self.scratch = tempfile.TemporaryDirectory()
        case.addCleanup(self.scratch.cleanup)
        self.root = self.scratch.name
        for path in sources:
            self.write(path, "object A\n")
        self.write("ratchets.tsv", REGISTRY)
        self.write("baseline.tsv", "limit\tuncovered\t0\n" + "".join(f"uncovered\t{p}\t{n}\n" for p, n in baseline.items()))
        self.write("reports/module.info", lcov(report))
        cli_harness.scratch_repo(self.root)

    def write(self, path: str, text: str) -> None:
        full = os.path.join(self.root, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w", encoding="utf-8") as f:
            f.write(text)

    def read(self, path: str) -> str:
        with open(os.path.join(self.root, path), encoding="utf-8") as f:
            return f.read()

    def run(self, *argv: str) -> Tuple[int, str]:
        env = cli_harness.isolated_env(os.environ, {"PYTHONPATH": LIBRARY})
        done = subprocess.run([sys.executable, "-B", *argv], cwd=self.root, env=env, capture_output=True, text=True, timeout=60)
        return done.returncode, done.stdout + done.stderr

    def weekly_step(self) -> Tuple[int, str, int, str]:
        """The workflow's step: the falls recorded, then the library's check."""
        falls, said = self.run(TOOL, "uncovered", "--out", "recorded.tsv")
        check, judged = self.run("-m", "ratchets.uncovered_gate", "check")
        return falls, said, check, judged

    def rows(self, path: str = "baseline.tsv") -> List[str]:
        return [line for line in self.read(path).splitlines() if line.startswith("uncovered\t")]


class WeeklyStepTest(unittest.TestCase):
    def test_falls_alone_pass_and_are_recorded_in_the_run_s_baseline(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/B.scala"], {"src/A.scala": 3, "src/B.scala": 1, "src/Deleted.scala": 2},
                            {"src/A.scala": (1, 2), "src/B.scala": (0, 1)})
        before, _ = checkout.run("-m", "ratchets.uncovered_gate", "check")
        self.assertEqual(1, before, "the library's fall lock alone refuses them")
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 0), (falls, check), said + judged)
        self.assertEqual(["uncovered\tsrc/A.scala\t1"], checkout.rows())
        self.assertEqual(checkout.read("baseline.tsv"), checkout.read("recorded.tsv"))
        self.assertIn("src/A.scala 3 -> 1", said)
        self.assertIn("src/B.scala 1 -> 0", said)
        self.assertIn("src/Deleted.scala 2 -> 0", said)
        self.assertIn("3 file(s) fell by 5", said)

    def test_a_rise_fails_the_step_and_is_never_recorded_beside_the_falls(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/B.scala", "src/New.scala"], {"src/A.scala": 3, "src/B.scala": 2},
                            {"src/A.scala": (5, 0), "src/B.scala": (1, 1), "src/New.scala": (1, 0)})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertEqual(["uncovered\tsrc/A.scala\t3", "uncovered\tsrc/B.scala\t1"], checkout.rows("recorded.tsv"))
        self.assertIn("src/A.scala", judged)
        self.assertIn("src/New.scala", judged)
        self.assertNotIn("fell below", judged.lower())

    def test_a_file_no_report_names_keeps_its_row_so_the_gate_still_refuses_it(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/Unmeasured.scala"], {"src/A.scala": 1, "src/Unmeasured.scala": 4},
                            {"src/A.scala": (1, 0)})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertIn("uncovered\tsrc/Unmeasured.scala\t4", checkout.rows())
        self.assertIn("src/Unmeasured.scala", judged)

    def test_no_report_is_could_not_measure_and_the_baseline_is_untouched(self) -> None:
        checkout = Checkout(self, ["src/A.scala"], {"src/A.scala": 1}, {})
        os.remove(os.path.join(checkout.root, "reports/module.info"))
        written = checkout.read("baseline.tsv")
        falls, said = checkout.run(TOOL, "uncovered")
        self.assertEqual(2, falls, said)
        self.assertEqual(written, checkout.read("baseline.tsv"))


class RecordedTest(unittest.TestCase):
    def test_only_the_gate_s_kind_falls_and_other_rows_stay(self) -> None:
        rows, falls = report_gate_falls.recorded(
            "uncovered", {("limit", "uncovered"): 0.0, ("uncovered", "a"): 2.0, ("other", "a"): 5.0}, {"a": 1}, lambda _: True)
        self.assertEqual({("limit", "uncovered"): 0.0, ("uncovered", "a"): 1.0, ("other", "a"): 5.0}, rows)
        self.assertEqual([report_gate_falls.Fall("a", 2.0, 1.0)], falls)


INTRODUCTIONS = "test/resources/mutants-introductions.tsv"
MUTANTS_REGISTRY = ("setting\tmutants-reports\ttarget/stryker4s-report/*/report.json\nsetting\tmutants-baseline\tbaseline.tsv\n"
                    f"table\t{INTRODUCTIONS}\ttrailers=Mutation:module;limited=yes\n")
INTRODUCTIONS_HEADER = "# the introductions\n"


def module_sources() -> Dict[str, List[Tuple[str, int]]]:
    """One source per shard of every production module (shard 0: an unsharded module), as the pinned shard file has them."""
    return {module: [(f"{module}/src/main/scala/S{shard}.scala", shard) for shard in
                     (range(1, report_gate_falls.SHARDED_MODULES[module] + 1) if module in report_gate_falls.SHARDED_MODULES else [0])]
            for module in report_gate_falls.PRODUCTION_MODULES}


class MutantsCheckout(Checkout):
    """Every production module with a source per shard; `survivors` a report's files (path -> Survived mutants), one report a row."""

    def __init__(self, case: unittest.TestCase, baseline: Dict[str, int], introduced: Dict[str, int],
                 survivors: Dict[str, int], left_out: Tuple[str, ...] = ()) -> None:
        sources = module_sources()
        self.scratch = tempfile.TemporaryDirectory()
        case.addCleanup(self.scratch.cleanup)
        self.root = self.scratch.name
        for module, shards in sources.items():
            for path, _ in shards:
                self.write(path, "object A\n")
        self.write("ratchets.tsv", MUTANTS_REGISTRY)
        self.write("baseline.tsv", "limit\tsurviving-mutants\t0\n" + "".join(f"surviving-mutants\t{p}\t{n}\n" for p, n in baseline.items()))
        self.write(INTRODUCTIONS, INTRODUCTIONS_HEADER + "".join(
            f"module\t{m}\t2026-12-25\tmutation introduction: the module's first full run froze its surviving mutants as rows\t{n}\n"
            for m, n in introduced.items()))
        self.write("test/resources/mutation-shards.tsv", "".join(
            f"{module}\t{shard}\t{path}\n" for module, shards in sources.items() for path, shard in shards if shard))
        for number, (module, shards) in enumerate(sources.items()):
            for path, shard in shards:
                if path not in left_out:
                    mutants = [{"status": "Survived"}] * survivors.get(path, 0) + [{"status": "Killed"}]
                    self.write(f"target/stryker4s-report/{number:02d}-{shard:02d}/report.json",
                               json.dumps({"schemaVersion": "2", "files": {path: {"mutants": mutants}}}))
        cli_harness.scratch_repo(self.root)

    def weekly_step(self) -> Tuple[int, str, int, str]:
        falls, said = self.run(TOOL, "mutants", "--out", "recorded.tsv", "--introductions-out", "introduced.tsv",
                               "--date", "2027-01-08", "--run", "Code reports run 7")
        check, judged = self.run("-m", "ratchets.mutants_gate", "check")
        return falls, said, check, judged

    def rows(self, path: str = "baseline.tsv") -> List[str]:
        return [line for line in self.read(path).splitlines() if line.startswith("surviving-mutants\t")]

    def modules(self, path: str = INTRODUCTIONS) -> Dict[str, str]:
        return {line.split("\t")[1]: line.split("\t")[4] for line in self.read(path).splitlines() if line.startswith("module\t")}


EVERY_MODULE_BUT_WEB = {"base": 0, "http": 0, "scrapers": 1, "common": 0, "identity": 0, "worker": 0}


class MutantsIntroductionTest(unittest.TestCase):
    def test_a_module_never_introduced_freezes_its_first_full_measurement_and_records_its_introduction(self) -> None:
        checkout = MutantsCheckout(self, {"scrapers/src/main/scala/S1.scala": 2}, EVERY_MODULE_BUT_WEB,
                                   {"scrapers/src/main/scala/S1.scala": 2, "web/src/main/scala/S1.scala": 3, "web/src/main/scala/S2.scala": 1})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 0), (falls, check), said + judged)
        self.assertEqual(["surviving-mutants\tscrapers/src/main/scala/S1.scala\t2", "surviving-mutants\tweb/src/main/scala/S1.scala\t3",
                          "surviving-mutants\tweb/src/main/scala/S2.scala\t1"], checkout.rows("recorded.tsv"))
        self.assertEqual(checkout.read("baseline.tsv"), checkout.read("recorded.tsv"))
        self.assertEqual("2", checkout.modules("introduced.tsv")["web"])
        self.assertIn("module\tweb\t2027-01-08\t", checkout.read("introduced.tsv"))
        self.assertIn("Code reports run 7", checkout.read("introduced.tsv"))
        self.assertEqual(checkout.read(INTRODUCTIONS), checkout.read("introduced.tsv"))
        self.assertTrue(checkout.read("introduced.tsv").startswith(INTRODUCTIONS_HEADER))
        self.assertIn("web: introduced, 2 file(s) with 4 surviving mutants frozen", said)
        tables, linted = checkout.run("-m", "ratchets.tables", "check")
        self.assertEqual(0, tables, linted)  # the written row's date, why and limit pass the table lint every push runs

    def test_an_introduction_without_its_date_is_could_not_measure_and_writes_nothing(self) -> None:
        checkout = MutantsCheckout(self, {}, EVERY_MODULE_BUT_WEB, {"web/src/main/scala/S1.scala": 3})
        written = checkout.read(INTRODUCTIONS)
        falls, said = checkout.run(TOOL, "mutants")
        self.assertEqual(2, falls, said)
        self.assertIn("web would be introduced: give the introduction's --date", said)
        self.assertEqual(written, checkout.read(INTRODUCTIONS))

    def test_a_module_introduced_at_zero_still_fails_on_a_rise_and_is_never_frozen(self) -> None:
        introduced = dict(EVERY_MODULE_BUT_WEB, web=0)
        checkout = MutantsCheckout(self, {}, introduced, {"base/src/main/scala/S0.scala": 1})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertEqual([], checkout.rows("recorded.tsv"))
        self.assertEqual({m: str(n) for m, n in introduced.items()}, checkout.modules("introduced.tsv"))
        self.assertIn("base/src/main/scala/S0.scala", judged)

    def test_an_introduced_module_s_rows_fall_and_rise_as_before(self) -> None:
        checkout = MutantsCheckout(self, {"scrapers/src/main/scala/S1.scala": 2, "scrapers/src/main/scala/S2.scala": 1},
                                   dict(EVERY_MODULE_BUT_WEB, web=0),
                                   {"scrapers/src/main/scala/S1.scala": 1, "scrapers/src/main/scala/S2.scala": 4})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertEqual(["surviving-mutants\tscrapers/src/main/scala/S1.scala\t1", "surviving-mutants\tscrapers/src/main/scala/S2.scala\t1"],
                         checkout.rows("recorded.tsv"))
        self.assertIn("scrapers/src/main/scala/S2.scala", judged)

    def test_a_module_with_no_report_is_could_not_measure_and_never_introduced_at_zero(self) -> None:
        checkout = MutantsCheckout(self, {}, EVERY_MODULE_BUT_WEB, {"web/src/main/scala/S1.scala": 3},
                                   left_out=("web/src/main/scala/S1.scala", "web/src/main/scala/S2.scala"))
        falls, said = checkout.run(TOOL, "mutants", "--introductions-out", "introduced.tsv")
        self.assertEqual(2, falls, said)
        self.assertNotIn("web", checkout.modules())
        self.assertIn("web: no report names a file of shard(s) 1, 2", said)

    def test_a_missing_shard_of_a_module_is_could_not_measure_and_the_rest_is_never_frozen(self) -> None:
        checkout = MutantsCheckout(self, {}, EVERY_MODULE_BUT_WEB, {"web/src/main/scala/S1.scala": 3},
                                   left_out=("web/src/main/scala/S2.scala",))
        falls, said = checkout.run(TOOL, "mutants")
        self.assertEqual(2, falls, said)
        self.assertNotIn("web", checkout.modules())
        self.assertEqual([], checkout.rows())
        self.assertIn("web: no report names a file of shard(s) 2", said)

    def test_an_introduced_module_with_no_report_is_could_not_measure_too(self) -> None:
        checkout = MutantsCheckout(self, {}, dict(EVERY_MODULE_BUT_WEB, web=0), {}, left_out=("base/src/main/scala/S0.scala",))
        falls, said = checkout.run(TOOL, "mutants")
        self.assertEqual(2, falls, said)
        self.assertIn("base: no report names a file of it", said)

    def test_the_checked_in_introductions_name_the_measured_modules_and_a_table_the_registry_lints(self) -> None:
        with open(os.path.join(ROOT, INTRODUCTIONS), encoding="utf-8") as f:
            modules = {line.split("\t")[1] for line in f.read().splitlines() if line.startswith("module\t")}
        self.assertEqual({"base", "http", "scrapers"}, modules)
        with open(os.path.join(ROOT, "ratchets.tsv"), encoding="utf-8") as f:
            self.assertIn(f"table\t{INTRODUCTIONS}\ttrailers=Mutation:module;limited=yes", f.read())


class WorkflowTest(unittest.TestCase):
    def workflow(self) -> str:
        with open(os.path.join(ROOT, ".github", "workflows", "code-reports.yml"), encoding="utf-8") as f:
            return f.read()

    def test_both_gates_record_their_falls_before_the_check_and_upload_the_baseline(self) -> None:
        text = self.workflow()
        for gate, module, baseline in (("uncovered", "uncovered_gate", "uncovered-baseline.tsv"),
                                       ("mutants", "mutants_gate", "mutants-baseline.tsv")):
            falls = f"scripts/ci/report_gate_falls.py {gate} --out target/{baseline}"
            self.assertIn(falls, text)
            self.assertLess(text.index(falls), text.index(f"python3 -B -m ratchets.{module} check"))
            self.assertIn(f"name: {gate}-baseline-recorded", text)
        self.assertIn("--introductions-out target/mutants-introductions.tsv", text)
        self.assertIn("target/mutants-introductions.tsv", text[text.index("name: mutants-baseline-recorded"):])


if __name__ == "__main__":
    unittest.main()
