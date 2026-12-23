"""scripts/ci/coupling_tables.py: the movies-only checks over the coupling tables, clean on the real tree and red on each planted
violation (a check that never went red proves nothing).
Run: python3 scripts/ci/coupling_tables_test.py"""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import coupling_tables as tables  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(HERE))
LAYERS = ("layer\t0\ttools\tutilities\nlayer\t1\tmodels\tdata\nlayer\t2\tsettings\tconfig\nlayer\t3\tservices\tthe application\n"
          "layer\t3\tclients\tclients\nlayer\t4\tcontrollers\tweb\nlayer\t5\tmodules\troots\n"
          "rank\t0\tservices.titles\tbottom\nrank\t1\tservices.identity\ttop\nrank\t0\tmodules\troots\nrank\t1\tmodules.wiring\tabove\n")
SOURCES = {"a.scala": "package services\npackage identity\nclass A", "b.scala": "package models\nclass B",
           "c.scala": "package modules.wiring\nclass C"}
HEADER = ["# THE COUPLING BASELINE", "# `kind<TAB>key<TAB>value`:"]
CONSTANTS = {"fanout": 9, "databag": 9}
BASELINE = "\n".join(HEADER + ["limit\tfanout\t9", "limit\tdatabag\t9", "ce\tmodels\t3", "distance\tservices.x\t30",
                               "distance-cap\tservices.x\t32"]) + "\n"


class RealTree(unittest.TestCase):
    def test_the_coupling_tables_are_clean(self) -> None:
        problems, coverage = tables.check(Files.here(), ROOT)
        self.assertEqual([], problems, coverage)


class RegistriesHoldingOnlyData(unittest.TestCase):
    def test_a_venue_roster_may_be_exempt(self) -> None:
        self.assertEqual([], tables.exempt_registries("registry\tservices.cinemas.*Venues\t2026-11-18\twhy\texempt\n"))

    def test_the_city_table_exempt_by_a_class_row_is_named(self) -> None:
        problems = tables.exempt_registries("class\tmodels.City\t2026-12-01\twhy\texempt\n")
        self.assertEqual(1, len(problems), problems)
        self.assertIn("models.City", problems[0])

    def test_the_country_table_exempt_by_a_wildcard_is_named(self) -> None:
        self.assertEqual(2, len(tables.exempt_registries("root\tmodels.*\t2026-12-01\twhy\texempt\n")))

    def test_the_polish_roster_registry_exempt_by_a_registry_row_is_named(self) -> None:
        problems = tables.exempt_registries("registry\tservices.cinemas.pl.PolishVenueRegistry\t2026-12-01\twhy\t12\n")
        self.assertEqual(1, len(problems), problems)

    def test_a_distance_only_row_does_not_count(self) -> None:
        self.assertEqual([], tables.exempt_registries("foundation\tmodels\t2026-11-18\twhy\texempt\n"))


class LayerTable(unittest.TestCase):
    def test_the_sample_table_is_clean(self) -> None:
        self.assertEqual([], tables.layer_table_shape(LAYERS))
        self.assertEqual([], tables.layer_table_places(LAYERS, SOURCES))

    def test_a_package_no_row_places_is_named(self) -> None:
        problems = tables.layer_table_places(LAYERS, {**SOURCES, "d.scala": "package fresh\nclass D"})
        self.assertEqual(["package fresh has no layer row"], problems)

    def test_an_unplaced_package_is_named_once_though_a_rank_row_sits_in_no_layer(self) -> None:
        problems = tables.layer_table_places(LAYERS + "rank\t0\tother\tu\n", {**SOURCES, "d.scala": "package fresh\nclass D"})
        self.assertEqual(["package fresh has no layer row"], problems)

    def test_a_package_of_an_ordered_layer_without_a_rank_is_named(self) -> None:
        problems = tables.layer_table_places(LAYERS, {**SOURCES, "d.scala": "package services.fresh\nclass D"})
        self.assertEqual(["package services.fresh sits in the ordered layer 3 and has no rank row"], problems)

    def test_a_package_moved_to_another_layer_is_named(self) -> None:
        problems = tables.layer_table_places(LAYERS.replace("layer\t1\tmodels", "layer\t3\tmodels"), SOURCES)
        self.assertTrue(any("models should sit in layer 1, not 3" in problem for problem in problems), problems)

    def test_an_unordered_composition_layer_is_named(self) -> None:
        problems = tables.layer_table_places(LAYERS.replace("rank\t0\tmodules\troots\n", "").replace("rank\t1\tmodules.wiring\tabove\n", ""),
                                             {"b.scala": SOURCES["b.scala"]})
        self.assertTrue(any("must be ordered" in problem for problem in problems), problems)

    def test_rows_of_another_shape_are_named(self) -> None:
        for bad, fragment in (("layer\tzero\ttools\tu\n", "`layer` row"), ("allow\tmodels->services\t \n", "its why is not empty"),
                              ("lyer\t0\ttools\tu\n", "unknown row kind"), ("rank\t2\tservices.titles\tagain\n", "two rank rows"),
                              ("rank\t0\tother\tu\n", "sits in no layer"), ("rank\t0\tservices.new\t \n", "has no why")):
            with self.subTest(bad=bad):
                self.assertTrue(any(fragment in problem for problem in tables.layer_table_shape(LAYERS + bad)), bad)

    def test_declared_packages_join_chained_clauses_and_skip_files_without_one(self) -> None:
        self.assertEqual({"services.identity", "models", "modules.wiring"}, tables.declared_packages(SOURCES))
        self.assertEqual(set(), tables.declared_packages({"x.scala": "class Alone"}))


class BaselineShape(unittest.TestCase):
    def problems(self, text: str) -> list:
        return tables.baseline_shape(text, HEADER, CONSTANTS)

    def test_the_sample_baseline_is_clean(self) -> None:
        self.assertEqual([], self.problems(BASELINE))

    def test_each_violation_is_named(self) -> None:
        for bad, fragment in ((BASELINE + "ce\tmodels\n", "not `kind key value`"), (BASELINE + "ce\tx\t1.5\n", "not a whole number"),
                              (BASELINE + "weird\tx\t1\n", "unknown kind weird"), (BASELINE + "ce\tmodels\t4\n", "two rows for ce models"),
                              (BASELINE.replace("distance-cap\tservices.x\t32", "distance-cap\tservices.x\t40"), "above its distance row"),
                              (BASELINE.replace("distance-cap\tservices.x\t32\n", ""), "has no distance-cap row"),
                              (BASELINE.replace("limit\tfanout\t9", "limit\tfanout\t10"), "limit fanout is 10, the library's is 9"),
                              (BASELINE.replace("limit\tdatabag\t9\n", ""), "limit databag is None"),
                              (BASELINE + "limit\textra\t1\n", "no limit the library names"),
                              ("# something else\n" + BASELINE, "does not open with the library's header"), ("", "holds no row")):
            with self.subTest(fragment=fragment):
                self.assertTrue(any(fragment in problem for problem in self.problems(bad)), (fragment, self.problems(bad)))


class FrozenOrExempted(unittest.TestCase):
    def test_a_baseline_key_also_kept_as_a_quality_exception_is_named(self) -> None:
        loaded = tables.load(Files.here(), ROOT)
        frozen = next(line for line in str(loaded["baseline"]).splitlines()
                      if line and not line.startswith(("#", "limit\t", "distance-cap\t")))
        kind, key = frozen.split("\t")[:2]
        loaded["kept"] = str(loaded["kept"]) + f"{kind}\t{key}\t2026-12-22\tplanted: frozen and exempted at once\t1\n"
        problems, _ = tables.judge(loaded)
        self.assertEqual([f"{tables.BASELINE_PATH} and {tables.QUALITY_EXCEPTIONS} both hold {kind} {key}"],
                         [problem.split(":")[0] for problem in problems])


if __name__ == "__main__":
    unittest.main()
