#!/usr/bin/env python3
"""scripts/mongo-indexes: the decision cases (every refusal alone, the apply paths, the listing) call the tool in process
with a scripted Runner, so no Mongo is touched; the black-box cases (help, bad arguments) run the real entry. The declared
list is held to the code here: each source exists and still creates indexes, and no main source creates indexes unlisted.
Never run against prod."""
from __future__ import annotations

import contextlib
import io
import json
import os
import re
import sys
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
import tool_process  # noqa: E402
from mongo import prod_ops_session  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mongo_indexes  # noqa: E402

TOOL = cli_harness.tool_path("scripts/mongo_indexes.py", "scripts/mongo-indexes")
ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
DAY = 24 * 3600
DECLARED = frozenset({("tasks", "dedupKey_1")})


def index(collection: str = "old", name: str = "x_1", db: str = "kinowo", unique: bool = False, ttl: bool = False,
          hidden: bool = False, ops: int = 0) -> dict:
    return {"db": db, "collection": collection, "name": name, "unique": unique, "ttl": ttl, "hidden": hidden, "ops": ops,
            "since": "2026-12-30T04:00:00.000Z"}


def reading(*indexes: dict, uptime: int = 8 * DAY) -> str:
    return json.dumps({"uptime": uptime, "indexes": list(indexes)})


class ScriptedRunner:
    def __init__(self, read: str) -> None:
        self.read, self.scripts = read, []  # type: str, List[str]

    def run(self, command: tool_process.Command) -> int:
        raise AssertionError("only capture is used")

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        js = command.argv[command.argv.index("--eval") + 1]
        self.scripts.append(js)
        return tool_process.Captured(0, "warning\n" + (self.read if "listDatabases" in js else '{"ok":1}') + "\n", "")

    def applied(self) -> List[str]:
        return [js for js in self.scripts if "listDatabases" not in js]


def run_in_process(runner: ScriptedRunner, argv: List[str]) -> "tuple[int, str, str]":
    out, err = io.StringIO(), io.StringIO()
    tool = mongo_indexes.IndexesTool(prod_ops_session.Mongosh({"MONGO_ROOT_URI": "mongodb://root@h/admin"}, runner), DECLARED)
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        code = tool.run(mongo_indexes.parse_arguments(argv))
    return code, out.getvalue(), err.getvalue()


class Refusals(unittest.TestCase):
    """Each case has ONE reason against it: removing that refusal from refusals_for fails exactly its case."""

    def refused(self, action: str, name: str, read: str, reason: str) -> None:
        runner = ScriptedRunner(read)
        code, _, err = run_in_process(runner, [action, name])
        self.assertEqual(1, code, err)
        self.assertIn(reason, err)
        self.assertEqual([], runner.applied())

    def test_an_index_code_declares_is_refused_for_hide_and_drop(self) -> None:
        for action in ("--hide", "--drop"):
            with self.subTest(action=action):
                self.refused(action, "tasks.dedupKey_1", reading(index("tasks", "dedupKey_1", hidden=True)), "code still declares it")

    def test_a_server_up_under_seven_days_is_refused_for_hide_and_drop(self) -> None:
        for action in ("--hide", "--drop"):
            with self.subTest(action=action):
                self.refused(action, "old.x_1", reading(index(hidden=True), uptime=7 * DAY - 1), "under 7 days")

    def test_an_index_with_ops_is_refused_for_hide_and_drop(self) -> None:
        for action in ("--hide", "--drop"):
            with self.subTest(action=action):
                self.refused(action, "old.x_1", reading(index(hidden=True, ops=1)), "1 ops since")

    def test_ops_in_one_database_refuse_the_name_everywhere(self) -> None:
        self.refused("--hide", "old.x_1", reading(index(db="a"), index(db="b", ops=5)), "b.old.x_1: it has 5 ops")

    def test_id_ttl_and_unique_indexes_are_refused(self) -> None:
        for case, reason in (("_id_", "_id_ is never touched"), ("t_1", "TTL"), ("u_1", "unique")):
            with self.subTest(case=case):
                held = index(name=case, ttl=case == "t_1", unique=case == "u_1")
                self.refused("--hide", f"old.{case}", reading(held), reason)

    def test_a_drop_of_an_index_not_hidden_is_refused(self) -> None:
        self.refused("--drop", "old.x_1", reading(index()), "not hidden yet")

    def test_a_name_no_database_holds_is_refused(self) -> None:
        self.refused("--hide", "old.nope_1", reading(index()), "no database holds it")

    def test_one_refused_name_applies_nothing_for_the_others(self) -> None:
        runner = ScriptedRunner(reading(index(name="a_1"), index(name="b_1", ops=3)))
        code, _, err = run_in_process(runner, ["--hide", "old.a_1", "old.b_1"])
        self.assertEqual(1, code, err)
        self.assertEqual([], runner.applied())

    def test_unhide_is_never_refused_by_the_safety_rules(self) -> None:
        runner = ScriptedRunner(reading(index("tasks", "dedupKey_1", hidden=True, ops=9, unique=True), uptime=60))
        code, _, _ = run_in_process(runner, ["--unhide", "tasks.dedupKey_1"])
        self.assertEqual(0, code)
        self.assertIn("hidden: false", runner.applied()[0])


class Applies(unittest.TestCase):
    def test_hide_runs_collmod_in_every_database_holding_it(self) -> None:
        runner = ScriptedRunner(reading(index(db="a"), index(db="b"), index(name="y_1", db="a")))
        code, out, _ = run_in_process(runner, ["--hide", "old.x_1"])
        self.assertEqual(0, code)
        self.assertEqual(2, len(runner.applied()))
        self.assertIn('getSiblingDB("a").runCommand({ collMod: "old", index: { name: "x_1", hidden: true } })', runner.applied()[0])
        self.assertIn("hide a.old.x_1", out)

    def test_drop_of_a_hidden_index_runs_dropindex(self) -> None:
        runner = ScriptedRunner(reading(index(hidden=True)))
        code, _, _ = run_in_process(runner, ["--drop", "old.x_1"])
        self.assertEqual(0, code)
        self.assertEqual(['print(JSON.stringify(db.getSiblingDB("kinowo").getCollection("old").dropIndex("x_1")))'], runner.applied())

    def test_hiding_a_hidden_index_and_unhiding_a_visible_one_change_nothing(self) -> None:
        for action, held in (("--hide", index(hidden=True)), ("--unhide", index())):
            with self.subTest(action=action):
                runner = ScriptedRunner(reading(held))
                code, out, _ = run_in_process(runner, [action, "old.x_1"])
                self.assertEqual(0, code)
                self.assertEqual([], runner.applied())
                self.assertIn("nothing to change", out)


class Listing(unittest.TestCase):
    def test_lists_per_database_with_ops_since_and_flags_the_undeclared(self) -> None:
        runner = ScriptedRunner(reading(index("tasks", "_id_"), index("tasks", "dedupKey_1", unique=True, ops=4),
                                        index("old", "x_1", db="kinowo_uk", hidden=True)))
        code, out, _ = run_in_process(runner, [])
        self.assertEqual(0, code)
        self.assertEqual([], runner.applied())
        self.assertIn("== kinowo: 2 indexes", out)
        self.assertIn("tasks.dedupKey_1\tops 4\tsince 2026-12-30T04:00:00.000Z\tunique", out)
        self.assertIn("old.x_1\tops 0\tsince 2026-12-30T04:00:00.000Z\thidden UNDECLARED", out)
        self.assertIn("summary: 3 indexes in 2 databases; 1 undeclared names: old.x_1", out)
        self.assertNotIn("_id_\tops 0\tsince 2026-12-30T04:00:00.000Z\tUNDECLARED", out)


class Arguments(cli_harness.ToolCase):
    TOOL = TOOL

    def test_bad_arguments_exit_2_before_the_vault_or_mongo_is_asked(self) -> None:
        for bad in (["--hide"], ["--hide", "noindot"], ["--hide", "--drop"], ["--apply", "a.b"], ["a.b"], ["--drop", "-x.y"]):
            with self.subTest(bad=bad):
                self.fakes.clear()
                done = self.run_tool(*bad, env={"PROD_OPS_TUNNELLED": None})
                self.assertEqual(2, done.code, done.output)
                self.assertEqual([], self.fakes.calls())

    def test_help_prints_the_header_and_exits_0(self) -> None:
        done = self.run_tool("--help")
        self.assertEqual(0, done.code, done.output)
        self.assertIn("--unhide NAME", done.stdout)


MARKER = re.compile(r"createIndex|MongoIndex\.ensure|MongoTtlIndex\.(ensure|reconcile)|DocumentExpiry\(|IndexModel\(")
HELPERS = {  # main sources that mention index calls without declaring an index of their own
    "common/src/main/scala/tools/MongoIndex.scala", "common/src/main/scala/tools/MongoStoreDocuments.scala",
    "common/src/main/scala/tools/MongoTtlIndex.scala", "common/src/main/scala/tools/StoreDocuments.scala",
    "common/src/main/scala/tools/TtlIndexMismatches.scala", "worker/src/main/scala/services/metrics/worker/TtlIndexMetrics.scala"}


def read_text(path: str) -> str:
    with open(path, encoding="utf-8") as handle:
        return handle.read()


def main_scala_with_index_calls() -> List[str]:
    found = []
    for module in sorted(os.listdir(ROOT)):
        base = os.path.join(ROOT, module, "src", "main", "scala")
        if module in ("itkit", "testkit"):
            continue  # test kits: no production index
        for folder, _, names in os.walk(base):
            for name in names:
                path = os.path.join(folder, name)
                if name.endswith(".scala") and MARKER.search(read_text(path)):
                    found.append(os.path.relpath(path, ROOT))
    return sorted(found)


class DeclaredListHeldToTheCode(unittest.TestCase):
    rows = [line.split("\t") for line in read_text(mongo_indexes.DECLARED_FILE).splitlines()
            if line.strip() and not line.startswith("#")]

    def test_every_row_has_three_columns_and_no_duplicate(self) -> None:
        self.assertTrue(all(len(r) == 3 for r in self.rows))
        self.assertEqual(len(self.rows), len({(r[0], r[1]) for r in self.rows}))

    def test_every_source_exists_and_still_creates_indexes(self) -> None:
        for source in sorted({r[2] for r in self.rows}):
            with self.subTest(source=source):
                self.assertTrue(os.path.exists(os.path.join(ROOT, source)), "gone: " + source)
                self.assertTrue(MARKER.search(read_text(os.path.join(ROOT, source))), "no index call in " + source)

    def test_no_main_source_creates_indexes_unlisted(self) -> None:
        listed = {r[2] for r in self.rows} | HELPERS
        self.assertEqual([], [s for s in main_scala_with_index_calls() if s not in listed],
                         "declares indexes: add its rows to test/resources/declared-mongo-indexes.tsv")

    def test_the_identity_trace_investigation_indexes_are_not_declared_by_production(self) -> None:
        declared = {(r[0], r[1]) for r in self.rows}
        for gone in ("rules_1", "film_1", "blocker_1"):
            self.assertNotIn(("identity_traces", gone), declared)


if __name__ == "__main__":
    unittest.main()
