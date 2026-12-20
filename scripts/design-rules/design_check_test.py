#!/usr/bin/env python3
# script-test-width: 3 (node-heavy: its JS extractor / report.js bursts of short-lived node processes; run-script-tests counts the extra cores)
"""The general rule core (scripts/design-rules/): every rule over every language's modules -- naming (suffix,
abbreviation, idioms), data or collaborator (effects, state, interfaces, the data guard, the closure), collaborator-only
fan-out, distance with V2 abstractness, layers, the design lint (adapters, state, import-time IO, the main guard), the
exemption lint -- each through its extractor (Python's `ast`, JS/TS's facts.js, Scala's text), and the one rules table
every language's constants agree with, and the `mixed` rule (a function performing an effect and deciding) over each
extractor's functions. DESIGN_RULES_UNDER_TEST names another copy of the core (the mutation test's)."""
from __future__ import annotations

import ast
import os
import re
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, List, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
CORE = os.environ.get("DESIGN_RULES_UNDER_TEST") or HERE
SCRIPTS = os.path.dirname(CORE)  # the core's own siblings: a mutated copy's lib and js-quality are read
sys.path[:0] = [CORE, os.path.join(SCRIPTS, "lib"), os.path.join(SCRIPTS, "ci"), os.path.join(SCRIPTS, "py-quality")]
import baseline_ratchet  # noqa: E402
import collaborators  # noqa: E402
import design_check  # noqa: E402
import design_lint  # noqa: E402
import exemptions  # noqa: E402
import table_files  # noqa: E402
import extractors  # noqa: E402
from code_tools import js_quality_tools  # noqa: E402
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import mobile_quality_ratchet  # noqa: E402
import naming  # noqa: E402
import optional_booleans  # noqa: E402
import packages  # noqa: E402
import python_facts  # noqa: E402
import rules_table  # noqa: E402
import scala_names  # noqa: E402
import splits  # noqa: E402
import thread_locals  # noqa: E402
from model import DataType, DispatchHead, Function, Module, Name  # noqa: E402

RULES = rules_table.load(Files.here().read_text, ROOT)
EXTRA = rules_table.parse("\n".join([
    "limit\tfanout\t2\tpy", "limit\tdistance\t0.2\tpy", "limit\tdistance-min-modules\t2\tpy",
    "limit\tdata-methods\t4\tpy", "limit\tdata-decisions\t9\tpy", "limit\tdatabag\t9\tpy", "limit\tdatafanout\t2\tpy",
    "limit\tmixed-cyclomatic\t3\tscala py js", "adapter\tpy\tlib/clock.py\tclock", "adapter\tpy\tlib/git_repo.py\tprocess", "adapter\tpy\tlib/io.py\tfiles storage network", "distance\tpy\tlib",
    "layer\tpy\tlib\t0\tthe library", "layer\tpy\ttools\t1\tthe tools"]))


def py(path: str, source: str, imports: Tuple[str, ...] = ()) -> Module:
    return python_facts.module(path, ast.parse(source), frozenset(imports))


def kinds(rows: List[Tuple[str, str, float]]) -> Dict[Tuple[str, str], float]:
    return {(k, key): v for k, key, v in rows}


PURE = "import dataclasses\n@dataclasses.dataclass(frozen=True)\nclass Point:\n    x: int\n\ndef twice(n):\n    return 2 * n\n"
RUNNER = "import subprocess\n\ndef run(argv):\n    return subprocess.run(argv)\n"


class NamingTest(unittest.TestCase):
    def test_a_forbidden_suffix_on_a_type_or_module_is_a_row(self) -> None:
        rows = kinds(naming.rows([py("tools/cache_utils.py", "class CacheManager:\n    pass\n")], RULES))
        self.assertIn(("suffix", "tools/cache_utils.py:CacheManager"), rows)
        self.assertIn(("suffix", "tools/cache_utils.py:cache_utils"), rows)

    def test_an_abbreviation_is_a_row_and_an_idiom_is_not(self) -> None:
        rows = kinds(naming.rows([py("tools/x.py", "def read_cfg():\n    pass\n\ndef parse_args():\n    pass\n")], RULES))
        self.assertIn(("abbreviation", "tools/x.py:read_cfg"), rows)
        self.assertNotIn(("abbreviation", "tools/x.py:parse_args"), rows)

    def test_words_split_every_case(self) -> None:
        self.assertEqual(("http", "error", "handler"), naming.words("HTTPErrorHandler"))
        self.assertEqual(("prune", "sweep"), naming.words("prune_sweep"))
        self.assertEqual(("day", "swipe"), naming.words("day-swipe"))

    def test_permuted_names_of_two_files_of_one_package_clash_and_of_one_file_do_not(self) -> None:
        clash = naming.permutations([py("tools/prune_sweep.py", ""), py("tools/sweep_prune.py", "")])
        self.assertEqual({("py", "tools"): {"prune_sweep": "tools/prune_sweep.py", "sweep_prune": "tools/sweep_prune.py"}}, clash)
        self.assertEqual({}, naming.permutations([py("tools/build_image.py", "class ImageBuild:\n    pass\n")]))

    def test_a_scala_sources_types_and_members_are_names(self) -> None:
        m = scala_names.module("worker/src/main/scala/a/A.scala", "package a\n\nfinal class FooImpl {\n  def readCfg(): Int = 1\n}\n")
        rows = kinds(naming.rows([m], RULES))
        self.assertIn(("suffix", "worker/src/main/scala/a/A.scala:FooImpl"), rows)
        self.assertIn(("abbreviation", "worker/src/main/scala/a/A.scala:readCfg"), rows)


class ThreadLocalTest(unittest.TestCase):
    """The owner's "remove all thread locals wherever possible and add a ratchet", 2026-12-06."""

    def test_python_counts_threading_local_and_context_var_however_written(self) -> None:
        source = ("import threading\nimport contextvars\nfrom threading import local as tl\nfrom contextvars import ContextVar\n"
                  "A = threading.local()\nB = contextvars.ContextVar('b')\nC = tl()\nD: ContextVar[int] = ContextVar('d')\n"
                  "# threading.local()\nNOTE = 'ContextVar'\n")
        self.assertEqual(5, py("tools/t.py", source).thread_locals)

    def test_a_module_with_none_is_no_row_and_another_local_is_no_thread_local(self) -> None:
        source = "import threading\nlocal = 1\nlock = threading.Lock()\n"
        self.assertEqual(0, py("tools/t.py", source).thread_locals)
        self.assertEqual([], thread_locals.rows([py("tools/t.py", source)]))

    def test_a_row_names_the_file_and_its_count(self) -> None:
        found = thread_locals.rows([py("tools/t.py", "import threading\nX = threading.local()\n")])
        self.assertEqual([("thread-local", "tools/t.py", 1)], found)


class OptionalBooleanTest(unittest.TestCase):
    """The owner's "no optional booleans if possible (unless for serialization / wire format) - use enums", 2026-12-05."""

    def test_scala_counts_each_option_boolean_in_code_but_not_in_comments_or_strings(self) -> None:
        text = ("object A {\n  def a(): Option[Boolean] = None\n  val b: Map[String, Option[ Boolean ]] = Map.empty\n"
                "  def c: Option[java.lang.Boolean] = None\n  // def d: Option[Boolean]\n  /* Option[Boolean] */\n"
                '  val e = "Option[Boolean]"\n  val f = """Option[Boolean]\n  more"""\n  def g: Option[Boolean] = None\n'
                "  def h: Option[String] = None\n  def i: Boolean = true\n}\n")
        self.assertEqual(4, optional_booleans.scala_count(text))
        self.assertEqual(4, scala_names.module("w/src/main/scala/A.scala", text).optional_booleans)

    def test_python_counts_each_three_state_boolean_form_once(self) -> None:
        source = ("from typing import Optional, Union\nimport typing\n"
                  "def a(x: Optional[bool]) -> bool | None: ...\n"
                  "def b(x: Union[bool, None], y: typing.Optional[bool] = None): ...\n"
                  "def c(x: None | bool | int): ...\n"
                  "def d(x: bool, y: Optional[str], z: int | None, w: bool | int): ...\n"
                  "# def e(x: Optional[bool])\nNOTE = 'bool | None'\n")
        self.assertEqual(5, py("tools/t.py", source).optional_booleans)

    def test_swift_counts_bool_question_and_optional_bool_but_not_comments_or_strings(self) -> None:
        text = ('struct A {\n  var a: Bool?\n  var b: Optional< Bool > = nil\n  func c() -> [String: Bool?] { [:] }\n'
                '  // var d: Bool?\n  /* var e: Bool? */\n  let f = "Bool?"\n  let g = """\n  Bool?\n  """\n'
                '  var h: Bool = true\n  var i: Int?\n  var j: Bool?\n}\n')
        self.assertEqual(4, optional_booleans.swift_count(text))

    def test_kotlin_counts_boolean_question_but_not_comments_or_strings(self) -> None:
        text = ('data class A(\n  val a: Boolean? = null,\n  val b: List<Boolean?>,\n  val c: Boolean,\n  val d: Int?,\n'
                '  // val e: Boolean?\n  /** [f] is a Boolean? */\n  val g: String = "Boolean?",\n  val h: Boolean?\n)\n')
        self.assertEqual(3, optional_booleans.kotlin_count(text))

    def test_the_mobile_files_are_the_mobile_quality_ratchets_production_code(self) -> None:
        for language, suffix in (("swift", ".swift"), ("kotlin", ".kt")):
            for path in ("ios/Kinowo/A", "ios/Tests/A", "ios/KinowoUITests/A", "android/app/src/main/j/A", "android/app/src/test/j/A",
                         "android/app/src/tuning/j/A", "android/app/src/noTuning/j/A", "android/app/src/androidTest/j/A"):
                self.assertEqual(mobile_quality_ratchet.held(language, path + suffix), extractors.mobile_held(language, path + suffix),
                                 (language, path))

    def test_swift_and_kotlin_files_are_rows_of_their_own_language(self) -> None:
        self.assertEqual("swift", extractors.language_of("ios/Kinowo/A.swift"))
        self.assertEqual("kotlin", extractors.language_of("android/app/src/main/j/A.kt"))

    def test_a_file_with_one_is_a_row_and_a_clean_one_is_none(self) -> None:
        dirty = py("tools/t.py", "def a(x: bool | None): ...\n")
        self.assertEqual({("optional-boolean", "tools/t.py"): 1}, kinds(optional_booleans.rows([dirty, py("tools/u.py", PURE)])))

    def test_the_scala_measure_reads_fixtures_testkit_and_itkit_but_holds_their_optional_booleans_only(self) -> None:
        text = "package tools\nobject FooImpl {\n  def readCfg(): Option[Boolean] = None\n}\n"
        with tempfile.TemporaryDirectory() as root:
            held = {"worker/src/fixtures/scala/tools/Fixture.scala": 1, "scrapers/src/fixtures/scala/F.scala": 1,
                    "testkit/src/main/scala/K.scala": 1, "itkit/src/main/scala/I.scala": 1, "worker/src/main/scala/P.scala": 1}
            skipped = ["testkit/src/test/scala/Spec.scala", "worker/src/test/scala/Spec.scala", "worker/src/it/scala/It.scala"]
            for path in list(held) + skipped:
                os.makedirs(os.path.dirname(os.path.join(root, path)), exist_ok=True)
                with open(os.path.join(root, path), "w", encoding="utf-8") as f:
                    f.write(text)
            modules = extractors.scala_modules(Files.here(), root, set())
            self.assertEqual(held, {path: m.optional_booleans for path, m in modules.items()})
            self.assertEqual((), modules["worker/src/fixtures/scala/tools/Fixture.scala"].names)  # naming holds production's names only
            self.assertNotEqual((), modules["worker/src/main/scala/P.scala"].names)

    def test_a_wire_format_file_is_an_exemption_row_not_a_baseline_row(self) -> None:
        held = set(exemptions.parse(table_files.text_of(Files.here(), ROOT, exemptions.TABLE)))
        self.assertIn(("optional-boolean", "common/src/main/scala/services/scrapes/ScrapeArchiveCodecs.scala"), held)
        self.assertEqual([], [p for p in exemptions.row_problems(exemptions.parse(table_files.text_of(Files.here(), ROOT, exemptions.TABLE))) if "optional-boolean" in p])


class CollaboratorTest(unittest.TestCase):
    def test_effects_state_interfaces_and_logic_in_data_make_a_collaborator_and_pure_data_does_not(self) -> None:
        logic = "import dataclasses\n@dataclasses.dataclass\nclass Bag:\n" + "".join(
            f"    def m{n}(self):\n        if self:\n            return 1\n        return 2\n" for n in range(5))
        modules = {m.path: m for m in [
            py("a/pure.py", PURE), py("a/runner.py", RUNNER), py("a/state.py", "SEEN = []\n\ndef see(x):\n    SEEN.append(x)\n"),
            py("a/port.py", "from typing import Protocol\nclass Port(Protocol):\n    def go(self) -> None: ...\n"),
            py("a/bag.py", logic), py("a/user.py", "import runner\n", ("a/runner.py",))]}
        found = collaborators.collaborators(modules, RULES)
        self.assertEqual({"a/runner.py", "a/state.py", "a/port.py", "a/bag.py", "a/user.py"}, found)

    def test_a_reference_alone_is_no_effect_but_an_environment_read_is(self) -> None:
        self.assertEqual({}, py("a.py", "import subprocess\ntry:\n    pass\nexcept OSError:\n    pass\nPIPE = subprocess.PIPE\n").effects)
        raised = "import subprocess\ndef fail(argv):\n    raise subprocess.CalledProcessError(124, argv, '', 'timed out')\n"
        self.assertEqual({}, py("a.py", raised).effects)  # an exception built and raised runs no process
        self.assertEqual({"process": 1}, py("a.py", "import subprocess\ndef run(argv):\n    return subprocess.run(argv)\n").effects)
        self.assertEqual({"env": 1}, py("a.py", "import os\nHOME = os.environ\n").effects)
        self.assertEqual({"clock": 1}, py("a.py", "from datetime import datetime\ndef now():\n    return datetime.now()\n").effects)

    def test_fan_out_counts_collaborators_only(self) -> None:
        data = [py(f"a/d{n}.py", PURE) for n in range(4)]
        users = [py(f"a/c{n}.py", RUNNER) for n in range(3)]
        wide_data = py("a/wide_data.py", "", tuple(m.path for m in data))
        wide = py("a/wide.py", "", tuple(m.path for m in users))
        modules = {m.path: m for m in [*data, *users, wide_data, wide]}
        found = collaborators.collaborators(modules, EXTRA)
        self.assertEqual(0, collaborators.fanout(wide_data, found))
        self.assertEqual(3, collaborators.fanout(wide, found))
        self.assertIn(("datafanout", "a/wide_data.py"), kinds(collaborators.rows(modules, EXTRA)))

    def test_a_data_type_naming_many_types_is_a_databag_row(self) -> None:
        fields = "".join(f"    f{n}: T{n}\n" for n in range(10))
        bag = py("a/bag.py", f"import dataclasses\n@dataclasses.dataclass\nclass Wide:\n{fields}")
        self.assertIn(("databag", "a/bag.py:Wide"), kinds(collaborators.rows({bag.path: bag}, EXTRA)))

    def test_a_wide_data_type_past_the_logic_cut_is_no_databag(self) -> None:
        # the owner, 2026-12-17: the logic rule already counts it a collaborator; its plain twin above stays a bag
        fields = "".join(f"    f{n}: T{n}\n" for n in range(10))
        methods = "".join(f"    def m{n}(self) -> int:\n        return 1 if self.f{n} else 0\n" for n in range(5))
        scorer = py("a/scorer.py", f"import dataclasses\n@dataclasses.dataclass\nclass Wide:\n{fields}{methods}")
        self.assertTrue(collaborators.carries_logic(scorer, EXTRA))
        self.assertNotIn(("databag", "a/scorer.py:Wide"), kinds(collaborators.rows({scorer.path: scorer}, EXTRA)))


class PackagesTest(unittest.TestCase):
    def test_distance_counts_collaborators_only_in_its_abstractness(self) -> None:
        port = py("lib/port.py", "from typing import Protocol\nclass Port(Protocol):\n    def go(self) -> None: ...\n")
        modules = {m.path: m for m in [port, py("lib/data.py", PURE), py("tools/t.py", "", ("lib/port.py", "lib/data.py"))]}
        found = collaborators.collaborators(modules, EXTRA)
        # lib: I = 0 (used, uses nothing); A = 1 abstract / 1 collaborator (the data module dilutes nothing): D = 0
        self.assertEqual(0.0, packages.distance("lib", modules, found))

    def test_an_upward_edge_and_an_unplaced_directory_are_rows(self) -> None:
        modules = {m.path: m for m in [py("lib/a.py", "", ("tools/t.py",)), py("tools/t.py", ""), py("new/n.py", "")]}
        rows = kinds(packages.rows("py", modules, set(), EXTRA))
        self.assertIn(("layer", "lib->tools"), rows)
        self.assertIn(("unplaced", "new"), rows)
        self.assertIn(("dircycle", "lib|tools"), kinds(packages.rows("py", {**modules, "tools/t.py": py("tools/t.py", "", ("lib/a.py",))}, set(), EXTRA)))


class DesignLintTest(unittest.TestCase):
    def test_a_direct_clock_outside_its_adapter_is_a_row_and_inside_it_is_not(self) -> None:
        source = "import time\n\ndef stamp():\n    return time.time() + time.time()\n"
        rows = kinds(design_lint.rows([py("tools/t.py", source), py("lib/clock.py", source)], EXTRA))
        self.assertEqual({("effect", "tools/t.py"): 1}, rows)  # one effect touched, however often

    def test_files_storage_and_network_outside_their_adapters_are_a_row_each_counted_by_use(self) -> None:
        source = ("import sqlite3\nimport time\nimport urllib.request\n\ndef keep(path, url):\n"
                  "    with open(path) as f:\n        f.read()\n    open(path + '.bak', 'w').close()\n"
                  "    sqlite3.connect(path)\n    return urllib.request.urlopen(url, timeout=time.time())\n")
        rows = kinds(design_lint.rows([py("tools/io.py", source), py("lib/io.py", source)], EXTRA))
        self.assertEqual({("effect", "tools/io.py"): 1, ("effect", "tools/io.py:files"): 2,
                          ("effect", "tools/io.py:storage"): 1, ("effect", "tools/io.py:network"): 1,
                          ("effect", "lib/io.py"): 1}, rows)  # the adapter's own clock is still a row: not its effect

    def test_module_state_written_by_a_function_is_a_row_and_a_constant_or_a_local_is_not(self) -> None:
        source = ("CACHE = {}\nNAMES = ('a',)\nCOUNT = 0\n\ndef put(k):\n    CACHE[k] = 1\n\ndef bump():\n    global COUNT\n"
                  "    COUNT += 1\n\nTOTAL = []\n\ndef local():\n    TOTAL = []\n    TOTAL.append(1)\n")
        self.assertEqual(("CACHE", "COUNT"), py("t.py", source).state)
        self.assertEqual(("t.py",), tuple(key for (k, key) in kinds(design_lint.rows([py("t.py", source)], RULES)) if k == "state"))

    def test_io_at_import_is_a_row_and_the_main_guard_is_the_root(self) -> None:
        at_import = py("t.py", "import os\nHOME = os.environ['HOME']\n")
        rooted = py("t.py", "import os\n\ndef main():\n    return os.environ\n\nif __name__ == '__main__':\n    print(os.environ)\n")
        self.assertEqual(1, at_import.import_io)
        self.assertEqual(0, rooted.import_io)


MIXED = """import subprocess
import git_repo


def decide_and_run(paths):
    for p in paths:
        if p.endswith(".py"):
            subprocess.run(["x", p])


def decide(paths, repo):
    for p in paths:
        if p and repo.exists(p):
            return p


def run_once(argv):
    return subprocess.run(argv) or None


def through_the_adapter(rev):
    if rev:
        return git_repo.Repo.here().show(rev) or ""


def outer(paths):
    def inner(p):
        return subprocess.run(p)
    return [inner(p) for p in paths if p]


def main(argv):
    if argv and argv[0] == "-h":
        return subprocess.run(argv)


class Tool:
    def check(self, argv):
        if argv:
            return subprocess.run(argv) if argv[0] else None
"""


class MixedTest(unittest.TestCase):
    def test_a_function_both_performing_an_effect_and_deciding_is_a_row_valued_its_cyclomatic(self) -> None:
        rows = kinds(design_lint.mixed_rows(py("tools/t.py", MIXED), EXTRA))
        self.assertEqual({("mixed", "tools/t.py:decide_and_run"): 3, ("mixed", "tools/t.py:through_the_adapter"): 3,
                          ("mixed", "tools/t.py:Tool.check"): 3, ("mixed", "tools/t.py:outer"): 3}, rows)

    def test_a_pure_decision_over_an_injected_adapter_an_effect_alone_and_the_composition_root_are_no_row(self) -> None:
        rows = kinds(design_lint.mixed_rows(py("tools/t.py", MIXED), EXTRA))
        for name in ("decide", "run_once", "outer.inner", "main"):
            self.assertNotIn(("mixed", f"tools/t.py:{name}"), rows)

    def test_a_decision_over_a_same_file_io_helper_counts_the_helpers_effect(self) -> None:
        rows = kinds(design_lint.mixed_rows(py("tools/s.py", SAME_FILE), EXTRA))
        self.assertEqual({("mixed", "tools/s.py:collect"): 3, ("mixed", "tools/s.py:deep"): 3,
                          ("mixed", "tools/s.py:Tool.check"): 3}, rows)

    def test_a_thin_io_leaf_a_pure_cycle_and_a_thin_dispatch_over_same_file_helpers_are_no_row(self) -> None:
        rows = kinds(design_lint.mixed_rows(py("tools/s.py", SAME_FILE), EXTRA))
        for name in ("thin_leaf", "looped", "thin", "pure", "Tool.method_named_like_a_builtin", "Tool.sorted"):
            self.assertNotIn(("mixed", f"tools/s.py:{name}"), rows)

    def test_a_functions_local_calls_are_resolved_to_the_same_file_functions_it_reaches(self) -> None:
        facts = {f.name: f for f in py("tools/s.py", SAME_FILE).functions}
        self.assertEqual(frozenset({"_read"}), facts["collect"].local_calls)
        self.assertEqual(frozenset({"Tool._load"}), facts["Tool.check"].local_calls)
        self.assertEqual(frozenset(), facts["Tool.method_named_like_a_builtin"].local_calls)  # `sorted` is the builtin
        self.assertEqual(frozenset({"outer.inner"}), {f.name: f for f in py("tools/t.py", MIXED).functions}["outer"].local_calls)

    def test_an_adapter_modules_own_functions_are_the_leaves(self) -> None:
        self.assertEqual([], design_lint.mixed_rows(py("lib/git_repo.py", MIXED), EXTRA))
        self.assertIn(("mixed", "tools/t.py:decide_and_run"), kinds(design_lint.rows([py("tools/t.py", MIXED)], EXTRA)))

    def test_a_functions_facts_are_its_own_body_and_count_each_boolean_operator(self) -> None:
        facts = {f.name: f for f in py("tools/t.py", MIXED).functions}
        self.assertEqual(({}, 3), (facts["outer"].effects, facts["outer"].cyclomatic))
        self.assertEqual({"process": 1}, facts["outer.inner"].effects)
        self.assertEqual(4, facts["decide"].cyclomatic)
        self.assertEqual(frozenset({"git_repo.Repo.here"}), facts["through_the_adapter"].calls)


    def test_branches_dispatching_on_a_pure_decision_are_not_counted_the_rest_are(self) -> None:
        rows = kinds(design_lint.mixed_rows(py("tools/d.py", DISPATCH), EXTRA))
        expected = {("mixed", f"tools/d.py:{name}"): 3 for name in ("inline", "fat", "computed", "on_effect", "through_helper", "interleaved")}
        if python_facts.MATCH is not None:
            expected[("mixed", "tools/d.py:guarded")] = 3
        self.assertEqual(expected, rows)  # `thin` and `thin_match`: their dispatch's branches left out, below the limit

    def test_a_dispatch_head_carries_its_branches_arms_and_the_effects_before_it(self) -> None:
        facts = {f.name: f for f in py("tools/d.py", DISPATCH).functions}
        head = facts["thin"].dispatch[0]
        self.assertEqual(("plans.decide", 1, (("effect:process",), ())), (head.call, head.branches, head.arms))
        self.assertEqual(("effect:process", "plans.decide"), facts["interleaved"].dispatch[1].before)
        self.assertEqual((), facts["inline"].dispatch)


SAME_FILE = """import subprocess
import plans


def _read(path):
    with open(path) as f:
        return f.read()


def _run(argv):
    return _spawn(argv)


def _spawn(argv):
    return subprocess.run(argv)


def _ping(n):
    return _pong(n - 1) if n else 0


def _pong(n):
    return _ping(n)


def collect(paths):
    out = []
    for p in paths:
        if p.endswith(".py"):
            out.append(_read(p))
    return out


def deep(paths):
    for p in paths:
        if p:
            _run([p])


def looped(n):
    for i in range(n):
        if i:
            _ping(i)


def thin_leaf(path):
    return _read(path)


def thin(paths):
    if not paths:
        return None
    verdict = plans.decide(paths)
    if verdict.run:
        _run(paths)
    else:
        print("skipping")


def pure(paths):
    return [p for p in paths if p and _ping(len(p))]


class Tool:
    def _load(self, path):
        return subprocess.run(path)

    def sorted(self, path):
        return subprocess.run(path)

    def check(self, paths):
        for p in paths:
            if p:
                self._load(p)

    def method_named_like_a_builtin(self, paths):
        for p in paths:
            if p and len(p) > 1:
                return sorted(p)
"""


DISPATCH = """import subprocess
import plans


def thin(paths):
    if not paths:
        return None
    verdict = plans.decide(paths)
    if verdict.run:
        subprocess.run(paths)
    else:
        print(f"skipping {len(paths) * 2}")


def inline(paths):
    if not paths:
        return None
    if paths[0] == "-":
        subprocess.run(paths)


def fat(paths):
    if not paths:
        return None
    if plans.decide(paths):
        subprocess.run(paths)
        subprocess.run(paths)


def computed(paths):
    if not paths:
        return None
    if plans.decide(paths):
        subprocess.run(paths + ["-v"])


def on_effect(paths):
    if not paths:
        return None
    if subprocess.run(paths):
        subprocess.run(paths)


def probe(paths):
    return subprocess.run(paths)


def through_helper(paths):
    if not paths:
        return None
    if probe(paths):
        subprocess.run(paths)


def interleaved(paths):
    if not paths:
        return None
    if plans.decide(paths):
        subprocess.run(paths)
    found = subprocess.run(paths)
    if plans.decide(found):
        subprocess.run(paths)
""" + ("" if python_facts.MATCH is None else """

def thin_match(paths):
    match plans.decide(paths):
        case "run":
            subprocess.run(paths)
        case _:
            pass


def guarded(paths):
    match plans.decide(paths):
        case "run" if paths:
            subprocess.run(paths)
        case _:
            pass
""")


CORE = "import subprocess\n\ndef run_git(a):\n    return subprocess.run(a)\n\ndef keep(a):\n    return subprocess.run(a)\n"
GITREPO = "import subprocess\n\ndef run_git(a):\n    return subprocess.run(a)\n"
NET = "import urllib.request\n\ndef get(u):\n    return urllib.request.urlopen(u)\n"


class SplitTest(unittest.TestCase):
    """The split credit (splits.py): `split of lib/core.py into lib/gitrepo.py`, an importer's use of run_git moved."""

    def sides(self, head_user: str, head_imports: Tuple[str, ...], extra: str = "",
              base_user: str = "import core\ncore.run_git(1)\ncore.keep(2)\n"):
        base = {m.path: m for m in [py("lib/core.py", CORE), py("lib/net.py", NET),
                                    py("tools/t.py", base_user, ("lib/core.py",))]}
        head = {m.path: m for m in [py("lib/core.py", "import subprocess\n\ndef keep(a):\n    return subprocess.run(a)\n"),
                                    py("lib/gitrepo.py", GITREPO + extra), py("lib/net.py", NET),
                                    py("tools/t.py", head_user, head_imports)]}
        found = (collaborators.collaborators(base, EXTRA), collaborators.collaborators(head, EXTRA))
        fanouts = tuple({p: collaborators.fanout(m, c) for p, m in side.items()} for side, c in zip((base, head), found))
        return (base, head), found, fanouts

    def refusals(self, head_user: str, head_imports: Tuple[str, ...], extra: str = "",
                 grown=(("fanout", "tools/t.py", None, 2),)) -> List[str]:
        sides, found, fanouts = self.sides(head_user, head_imports, extra)
        return splits.refusals("split of lib/core.py into gitrepo", list(grown), sides, found, fanouts)

    def test_an_importer_using_the_moved_code_is_credited(self) -> None:
        user = "import core\nimport gitrepo\ngitrepo.run_git(1)\ncore.keep(2)\n"
        self.assertEqual([], self.refusals(user, ("lib/core.py", "lib/gitrepo.py")))

    def test_an_importer_gaining_an_unrelated_collaborator_is_refused(self) -> None:
        user = "import core\nimport gitrepo\nimport net\ngitrepo.run_git(1)\ncore.keep(2)\nnet.get(3)\n"
        found = self.refusals(user, ("lib/core.py", "lib/gitrepo.py", "lib/net.py"))
        self.assertIn("tools/t.py gained lib/net.py, no piece of lib/core.py", found)
        self.assertTrue(any("more than the 1 piece" in r for r in found), found)

    def test_a_name_read_from_the_piece_that_x_never_held_is_refused(self) -> None:
        user = "import core\nimport gitrepo\ngitrepo.fresh(1)\ncore.keep(2)\n"
        found = self.refusals(user, ("lib/core.py", "lib/gitrepo.py"), "\ndef fresh(a):\n    return a\n")
        self.assertEqual(["tools/t.py reads fresh from lib/gitrepo.py: not code it read from lib/core.py at the base"], found)

    def test_a_name_x_held_that_the_importer_never_read_from_x_is_refused(self) -> None:
        user = "import core\nimport gitrepo\ngitrepo.run_git(1)\ncore.keep(2)\n"
        sides, found, fanouts = self.sides(user, ("lib/core.py", "lib/gitrepo.py"), base_user="import core\ncore.keep(2)\n")
        refused = splits.refusals("split of lib/core.py into gitrepo", [("fanout", "tools/t.py", None, 2)], sides, found,
                                  fanouts)
        self.assertIn("tools/t.py reads run_git from lib/gitrepo.py: not code it read from lib/core.py at the base", refused)

    def test_a_piece_naming_no_measured_module_is_refused(self) -> None:
        sides, found, fanouts = self.sides("import core\ncore.keep(2)\n", ("lib/core.py",))
        self.assertEqual(["`split of lib/core.py into gitrepo, nowhere`: each must name one measured module"],
                         splits.refusals("split of lib/core.py into gitrepo, nowhere", [], sides, found, fanouts))

    def test_another_kinds_rise_and_a_malformed_split_are_refused(self) -> None:
        user = "import core\nimport gitrepo\ngitrepo.run_git(1)\ncore.keep(2)\n"
        found = self.refusals(user, ("lib/core.py", "lib/gitrepo.py"), grown=(("distance", "lib", 0.1, 0.3),))
        self.assertEqual(["distance lib: a split excuses importers' fan-out only"], found)
        sides, collab, fanouts = self.sides(user, ("lib/core.py", "lib/gitrepo.py"))
        self.assertEqual(1, len(splits.refusals("split of nothing.py into gitrepo", [], sides, collab, fanouts)))
        self.assertEqual(("x", ["a", "b"]), splits.parse("split of x into a, b"))
        self.assertIsNone(splits.parse("a reason"))


class ExemptionsTest(unittest.TestCase):
    def test_a_generic_or_undated_why_is_refused_and_a_specific_one_passes(self) -> None:
        bad = exemptions.parse("effect\ttools/t.py\tyesterday\tneeded for now\n")
        problems = exemptions.row_problems(bad)
        self.assertTrue(any("no YYYY-MM-DD date" in p for p in problems), problems)
        self.assertTrue(any("`for now` is generic" in p for p in problems), problems)
        good = exemptions.parse("effect\ttools/t.py\t2026-11-26\tprocess adapter: runs the one git binary for every"
                                " reader, which receive its runner\n")
        self.assertEqual([], exemptions.row_problems(good))

    def test_a_scope_the_push_introduces_freezes_up_to_its_limit_of_new_rows_and_no_other_scope_does(self) -> None:
        """THE INTRODUCTION: a scope row new in the push admits its findings as new baseline rows, up to its limit; a
        scope already at the base, a key outside it, or one more row than the limit are growth as before."""
        why = "Twirl inline scripts: the design lint now reads each template's inline script as its virtual file"
        now = design_check.scopes_in(f"scope\tweb/twirl/\t2026-12-16\t{why}\t2\nscope\tios/\t2026-12-01\t{why}\t5\n")
        self.assertEqual({"web/twirl/": 2.0, "ios/": 5.0}, now)
        scopes = design_check.introduced(now, [design_check.scopes_in(f"scope\tios/\t2026-12-01\t{why}\t5\n")])
        self.assertEqual({"web/twirl/": 2.0}, scopes, "a scope already at the base introduces nothing")
        fresh = design_check.fresh_under(scopes)
        old = {("limit", "state"): 0.0, ("state", "a.js"): 1.0}
        two = {**old, ("state", "web/twirl/a.html.script1.js"): 1.0, ("mixed", "web/twirl/a.html.script1.js:f"): 3.0}
        self.assertTrue(fresh("state", "web/twirl/a.html.script1.js", old, two, baseline_ratchet.Renames()))
        three = {**two, ("unplaced", "web/twirl"): 1.0, ("state", "web/twirl/b.html.script1.js"): 1.0}
        self.assertFalse(fresh("state", "web/twirl/a.html.script1.js", old, three, baseline_ratchet.Renames()), "past the limit")
        self.assertFalse(fresh("state", "b.js", old, {**old, ("state", "b.js"): 1.0}, baseline_ratchet.Renames()), "outside every scope")
        self.assertFalse(design_check.fresh_under({})("state", "web/twirl/a.html.script1.js", old, two, baseline_ratchet.Renames()))
        self.assertTrue(design_check.under("web/twirl/a.js->web/twirl/b.js", "web/twirl/"))
        self.assertFalse(design_check.under("web/twirl/a.js->web/x.js", "web/twirl/"), "an edge leaving the scope")
        self.assertEqual(["A"], design_check.pushed_bases(["A..B"], "F"))
        self.assertEqual(["F"], design_check.pushed_bases([], "F"))
        self.assertEqual(["HEAD"], design_check.pushed_bases([], None))

    def test_an_exempted_key_is_held_to_its_limit(self) -> None:
        """An exemption admits its key up to the value it was exempted at, not for good: a rise past it, a fall below
        it, a key gone and a row with no limit are each refused; at its limit it passes."""
        why = "test-world builder: makes each scenario's temp root and removes it whole"
        table = exemptions.limits(f"effect\ttools/t.py:files\t2026-11-27\t{why}\t2\neffect\ttools/u.py\t2026-11-27\t{why}\n")
        self.assertEqual({("effect", "tools/t.py:files"): 2.0, ("effect", "tools/u.py"): None}, table)
        at = {("effect", "tools/t.py:files"): 2.0, ("effect", "tools/u.py"): 1.0}
        self.assertEqual(["effect tools/u.py: no `limit` column (the value it measured when exempted: 1)"],
                         exemptions.limit_problems(table, at))
        rose = exemptions.limit_problems(table, {**at, ("effect", "tools/t.py:files"): 3.0}, lambda key: key != "tools/u.py")
        self.assertEqual(["effect tools/t.py:files: 3, past its exemption's limit 2 -- cut it back, or raise the limit"
                          " with the kind's trailer"], rose)
        fell = exemptions.limit_problems(table, {("effect", "tools/t.py:files"): 1.0}, lambda key: key != "tools/u.py")
        self.assertIn("fell to 1, below its exemption's limit 2", fell[0])
        gone = exemptions.limit_problems(table, {}, lambda key: key != "tools/u.py")
        self.assertEqual(["effect tools/t.py:files: within its rule now (or gone): strike its exemption"], gone)
        self.assertEqual([], exemptions.limit_problems(table, {}, lambda _key: False), "a language not measured: not judged")

    def test_a_limit_raised_or_dropped_is_a_row_loosened_and_one_written_where_none_was_is_not(self) -> None:
        why = "test-world builder: makes each scenario's temp root and removes it whole"
        rose = exemptions.added_rows(("effect",))
        bare, at_two = f"effect\ttools/t.py\t2026-11-27\t{why}\n", f"effect\ttools/t.py\t2026-11-27\t{why}\t2\n"
        self.assertEqual(["exemption effect tools/t.py added"], rose("", at_two))
        self.assertEqual([], rose(bare, at_two), "the limit backfilled")
        self.assertEqual([], rose(at_two, at_two.replace("\t2\n", "\t1\n")), "a lowered limit")
        self.assertEqual(["exemption effect tools/t.py loosened"], rose(at_two, at_two.replace("\t2\n", "\t3\n")))
        self.assertEqual(["exemption effect tools/t.py loosened"], rose(at_two, bare))
        self.assertEqual({("effect", "tools/t.py"): ("2026-11-27", why)}, exemptions.parse(at_two), "parse's columns unchanged")

    def test_another_repositorys_table_path_is_read(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(os.path.join(root, "rules"))
            with open(os.path.join(root, "rules", "own-exemptions.tsv"), "w") as f:
                f.write("effect\ttools/t.py\t2026-11-26\tprocess adapter: runs the one git binary for every reader\n")
            self.assertEqual({("effect", "tools/t.py")}, set(exemptions.parse(table_files.text_of(Files.here(), root, "rules/own-exemptions.tsv"))))
            self.assertEqual({}, exemptions.parse(table_files.text_of(Files.here(), root, exemptions.TABLE)))
            self.assertEqual([], exemptions.row_problems(exemptions.parse(table_files.text_of(Files.here(), root, "rules/own-exemptions.tsv"))))

    def test_the_rules_of_another_repositorys_table_are_loaded_and_its_name_is_in_the_errors(self) -> None:
        files = Files.in_memory("/repo")
        files.write_text("own-rules.tsv", "limit\tfanout\t7\tscala py js\n")
        self.assertEqual(7, rules_table.load(files.read_text, "/repo", "own-rules.tsv").limit("fanout"))
        files.write_text("bad.tsv", "limit\n")
        with self.assertRaisesRegex(ValueError, "bad.tsv:1"):
            rules_table.load(files.read_text, "/repo", "bad.tsv")

    def test_a_port_row_is_read_and_the_checkouts_table_registers_httpfetch(self) -> None:
        """A `port` row (quality.PortDecorators reads it in Scala) is a known kind: the table loads, and HttpFetch is a port."""
        port = rules_table.parse("port\tP Q\tForwardingP\tRealP\tFakeP\tClient.build\twhy\n").ports
        self.assertEqual((rules_table.Port(("P", "Q"), "ForwardingP", ("RealP",), ("FakeP",), ("Client.build",), "why"),), port)
        self.assertEqual(["HttpFetch"], [p.traits[0] for p in RULES.ports])


class GlobalAdapterTest(unittest.TestCase):
    """The lint's side of the page-global adapters, over modules written by hand: the JS extractor's leg (JsFactsTest) needs node,
    and the mutants of design_lint.py must be killed without it."""
    RULES = rules_table.parse("limit\tmixed-cyclomatic\t3\tjs\nadapter\tjs\tsrc/net.js\tnetwork storage")

    def modules(self) -> List[Module]:
        net = Module(language="js", path="src/net.js", package="src", globals=("sendRequest", "storedFlag"))
        util = Module(language="js", path="src/util.js", package="src", globals=("pureHelper",))
        page = Module(language="js", path="src/page.js", package="src", global_calls_at_load={"sendRequest": 1, "pureHelper": 1, "unknown": 1},
                      functions=(
                          Function("mixedCall", 1, cyclomatic=3, global_calls=frozenset({"sendRequest"})),
                          Function("pureCall", 2, cyclomatic=3, global_calls=frozenset({"pureHelper"})),
                          Function("headOnAdapter", 3, cyclomatic=4, global_calls=frozenset({"storedFlag"}),
                                   dispatch=(DispatchHead("global:storedFlag", 1, ((),), ("global:storedFlag",)),)),
                          Function("headOnPure", 4, cyclomatic=4, global_calls=frozenset({"pureHelper"}),
                                   dispatch=(DispatchHead("global:pureHelper", 1, ((),), ("global:pureHelper",)),))))
        return [net, util, page]

    def test_a_bare_call_of_an_adapters_global_is_an_effect_and_another_files_helper_is_not(self) -> None:
        rows = kinds(design_lint.rows(self.modules(), self.RULES))
        self.assertEqual({("mixed", "src/page.js:mixedCall"): 3, ("mixed", "src/page.js:headOnAdapter"): 4,
                          ("import-io", "src/page.js"): 1}, rows)

    def test_a_bare_call_of_another_files_global_reaching_an_adapter_is_an_effect_and_one_of_a_pure_global_is_not(self) -> None:
        """A helper moved to another classic script still reaches its IO (the owner, 2026-12-19: day-carousel.js's animateToDay
        -> swipe-hint.js's storage write): the reach follows bare calls of other files' globals, transitively."""
        hint = Module(language="js", path="src/hint.js", package="src", globals=("retireHint", "hintDue", "retireLater"),
                      functions=(Function("retireHint", 1, global_calls=frozenset({"storedFlag"})),
                                 Function("hintDue", 2),
                                 Function("retireLater", 3, local_calls=frozenset({"retireHint"}))))
        carousel = Module(language="js", path="src/carousel.js", package="src",
                          functions=(Function("toDay", 1, cyclomatic=3, global_calls=frozenset({"retireLater"})),
                                     Function("label", 2, cyclomatic=3, global_calls=frozenset({"hintDue"})),
                                     Function("headOnHelper", 3, cyclomatic=4, global_calls=frozenset({"retireHint"}),
                                              dispatch=(DispatchHead("global:retireHint", 1, ((),), ("global:retireHint",)),)),
                                     Function("viaImport", 4, cyclomatic=3, import_calls=frozenset({"src/hint.js#retireLater"})),
                                     Function("viaPureImport", 5, cyclomatic=3, import_calls=frozenset({"src/hint.js#hintDue"}))))
        rows = kinds(design_lint.rows(self.modules()[:2] + [hint, carousel], self.RULES))
        self.assertEqual({("mixed", "src/carousel.js:toDay"): 3, ("mixed", "src/carousel.js:headOnHelper"): 4,
                          ("mixed", "src/carousel.js:viaImport"): 3}, rows)

    def test_a_head_on_a_free_name_that_is_no_adapters_still_dispatches(self) -> None:
        page = self.modules()[2]
        decided = design_lint.through_globals(page.functions[3], {"storedFlag": "src/net.js"})
        self.assertEqual("local:pureHelper", decided.dispatch[0].call)
        self.assertEqual((), decided.dispatch[0].before)


@unittest.skipUnless(js_quality_tools.ready(os.path.join(SCRIPTS, "js-quality-report"), tool_git.shared_runner(), os.environ),
                     "the JS extractor's leg not run: node, and its tools or npm to install them, are not here")
class JsFactsTest(unittest.TestCase):
    def test_the_js_extractor_reads_effects_state_import_io_and_names(self) -> None:
        source = ("let count = 0;\nconst seen = [];\nconst LIMIT = 3;\nconst started = Date.now();\n"
                  "function readCfg() { count += 1; seen.push(new Date()); return LIMIT; }\n"
                  "function init() { const page = { n: 0 }; page.n = 1; return process.env.HOME; }\n"
                  "function load() { localStorage.getItem('k'); return fetch('/api'); }\n")
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(os.path.join(root, "src"))
            with open(os.path.join(root, "src", "page.js"), "w") as f:
                f.write(source)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            m = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())["src/page.js"]
        self.assertEqual(("count", "seen"), m.state)
        self.assertEqual(1, m.import_io)
        self.assertEqual({"clock": 2, "env": 1, "network": 1, "storage": 1}, m.effects)
        self.assertEqual({("effect", "src/page.js"): 2, ("effect", "src/page.js:network"): 1,
                          ("effect", "src/page.js:storage"): 1, ("import-io", "src/page.js"): 1,
                          ("state", "src/page.js"): 2}, kinds(design_lint.rows([m], RULES)))
        self.assertIn(("abbreviation", "src/page.js:readCfg"), kinds(naming.rows([m], RULES)))

    def test_a_twirl_templates_inline_script_is_held_as_production_js_and_its_data_blocks_are_not(self) -> None:
        """Each inline `<script>` is the virtual `<template>.scriptN.js` file jsquality measures: its effects, state, import-time
        IO and mixed functions are rows; a JSON or `src=` block, and a template whose script is pure, are none."""
        templates = {
            "web/src/main/twirl/views/page.scala.html": (
                '<script src="/a.js"></script>\n<script type="application/json">{"fetch": @data}</script>\n'
                "<script>\nlet loads = 0;\nconst started = Date.now();\n"
                "function load(a, b) { loads += 1; if (a && b) { return fetch('/x/@id'); } return null; }\n</script>\n"),
            "web/src/main/twirl/views/pure.scala.html": "<script>\nfunction twice(n) { return n > 1 ? 2 * n : n; }\n</script>\n"}
        with tempfile.TemporaryDirectory() as root:
            for path, text in templates.items():
                os.makedirs(os.path.join(root, os.path.dirname(path)), exist_ok=True)
                with open(os.path.join(root, path), "w") as f:
                    f.write(text)
            found = extractors.js_modules(tool_git.Git(tool_git.shared_runner(), dict(os.environ), root), Files.here(), set())
        script = "web/src/main/twirl/views/page.scala.html.script1.js"
        self.assertEqual({script, "web/src/main/twirl/views/pure.scala.html.script1.js"}, set(found))
        self.assertEqual("js", extractors.language_of(script))
        self.assertEqual({("effect", script): 1, ("effect", f"{script}:network"): 1, ("import-io", script): 1,
                          ("state", script): 1, ("mixed", f"{script}:load"): 3}, kinds(design_lint.rows(found.values(), RULES)))

    def test_a_bare_call_to_a_classic_script_adapters_function_is_a_call_into_that_adapter(self) -> None:
        """Pages load the shared adapters (network.js, clock.js, ...) as classic scripts, so their functions are globals: a bare
        call to one is an effect for `mixed` (a dispatch head on it too) and for import-io, where a call to a pure helper of a
        non-adapter file, or to a name a parameter or a local function shadows, is none."""
        sources = {
            "src/net.js": "function sendRequest(url) { return fetch(url); }\nfunction storedFlag(key) { return localStorage.getItem(key); }\n",
            "src/util.js": "function pureHelper(x) { return x; }\n",
            "src/page.js": (
                "function mixedCall(a, b) { if (a && b) { return sendRequest('/x'); } return null; }\n"
                "function pureCall(a, b) { if (a && b) { return pureHelper('/x'); } return null; }\n"
                "function shadowedByParameter(sendRequest, a, b) { if (a && b) { return sendRequest('/x'); } return null; }\n"
                "function shadowedByLocal(a, b) { function sendRequest() { return 1; } if (a && b) { return sendRequest(); } return null; }\n"
                "function headOnAdapter(a, b) { if (storedFlag(a)) { return 1; } return b && a ? 2 : 3; }\n"
                "function headOnPure(a, b) { if (pureHelper(a)) { return 1; } return b && a ? 2 : 3; }\n"
                "sendRequest('/boot');\npureHelper(1);\n(function () { storedFlag('k'); })();\n"
                "function late() { sendRequest('/late'); }\n"),
            "src/shadow.js": "function sendRequest() { return 1; }\nsendRequest();\nfunction f(a, b) { if (a && b) { return sendRequest(); } return 0; }\n"}
        rules = rules_table.parse("limit\tmixed-cyclomatic\t3\tjs\nadapter\tjs\tsrc/net.js\tnetwork storage")
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(os.path.join(root, "src"))
            for path, text in sources.items():
                with open(os.path.join(root, path), "w") as f:
                    f.write(text)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            found = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())
        rows = kinds(design_lint.rows(found.values(), rules))
        self.assertEqual({("mixed", "src/page.js:mixedCall"): 3, ("mixed", "src/page.js:headOnAdapter"): 4,
                          ("import-io", "src/page.js"): 2}, {k: v for k, v in rows.items() if k[0] in ("mixed", "import-io")})
        self.assertEqual(("sendRequest", "storedFlag"), found["src/net.js"].globals)

    def test_a_call_through_an_import_reaching_an_effect_is_one_and_a_call_of_a_pure_import_is_not(self) -> None:
        """The reach follows a call of an imported function into its module, by name (a named import, a namespace's member,
        a destructured require), transitively; a pure function of the same module reached the same ways is none."""
        sources = {"src/store.ts": ("import fs from 'node:fs';\nexport function save(p: string) { fs.writeFileSync(p, ''); }\n"
                                    "export function saveLater(p: string) { save(p); }\nexport function label(p: string) { return p; }\n"),
                   "src/page.ts": ("import { saveLater, label } from './store';\nimport * as store from './store';\n"
                                   "export function push(a: string, b: string) { if (a && b) { saveLater(a); } }\n"
                                   "export function show(a: string, b: string) { if (a && b) { return label(a); } return ''; }\n"
                                   "export function viaNamespace(a: string, b: string) { if (a && b) { store.save(a); } }\n"
                                   "export function pureNamespace(a: string, b: string) { return a && b ? store.label(a) : ''; }\n"),
                   "src/legacy.js": ("const { saveLater } = require('./store');\n"
                                     "function keep(a, b) { if (a && b) { saveLater(a); } }\nmodule.exports = { keep };\n")}
        with tempfile.TemporaryDirectory() as root:
            for path, text in sources.items():
                os.makedirs(os.path.join(root, os.path.dirname(path)), exist_ok=True)
                with open(os.path.join(root, path), "w") as f:
                    f.write(text)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            found = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())
        rules = rules_table.parse("limit\tmixed-cyclomatic\t3\tjs\n")
        mixed = {k: v for k, v in kinds(design_lint.rows(found.values(), rules)).items() if k[0] == "mixed"}
        self.assertEqual({("mixed", "src/page.ts:push"): 3, ("mixed", "src/page.ts:viaNamespace"): 3,
                          ("mixed", "src/legacy.js:keep"): 3}, mixed)

    def test_the_js_extractor_counts_a_boolean_that_may_be_null_undefined_or_optional(self) -> None:
        source = ("export function a(x: boolean | null): boolean | undefined { return x ?? undefined; }\n"
                  "export interface Opts { flag?: boolean; on: boolean; name: string | null }\n"
                  "export function b(y?: boolean, z: boolean = false) { return y; }\n"
                  "// const c: boolean | null\nconst s = 'boolean | null';\n")
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(os.path.join(root, "src"))
            with open(os.path.join(root, "src", "opts.ts"), "w") as f:
                f.write(source)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            m = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())["src/opts.ts"]
        self.assertEqual(4, m.optional_booleans)

    def test_the_js_extractor_reads_each_functions_effects_adapter_and_local_calls_and_decisions(self) -> None:
        sources = {"src/exec.ts": "export function run(argv: string[]): string { return argv.join(' '); }\n",
                   "src/tool.ts": ("import { run } from './exec';\nimport fs from 'node:fs';\n"
                                   "export function decide(xs: string[], repo: { has(x: string): boolean }) {\n"
                                   "  for (const x of xs) { if (repo.has(x)) return x; }\n  return null;\n}\n"
                                   "export function mixed(p: string) {\n  if (p && fs.existsSync(p)) return 1;\n  return 0;\n}\n"
                                   "export function viaAdapter(xs: string[]) {\n  return xs.length > 1 && xs[0] ? run(xs) : '';\n}\n"
                                   "class Page { tick() { return Date.now() > 3 ? (Date.now() > 4 ? 1 : 2) : 0; } }\n"
                                   "function readIt(p: string) { return fs.readFileSync(p); }\n"
                                   "export function collect(xs: string[]) {\n  for (const x of xs) { if (x) readIt(x); }\n  return xs;\n}\n"
                                   "export function leaf(p: string) { return readIt(p); }\n"
                                   "class Store {\n  load(p: string) { return fs.readFileSync(p); }\n"
                                   "  check(xs: string[]) { for (const x of xs) { if (x) this.load(x); } }\n}\n")}
        with tempfile.TemporaryDirectory() as root:
            for path, text in sources.items():
                os.makedirs(os.path.join(root, os.path.dirname(path)), exist_ok=True)
                with open(os.path.join(root, path), "w") as f:
                    f.write(text)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            m = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())["src/tool.ts"]
        facts = {f.name: f for f in m.functions}
        self.assertEqual(({"files": 1}, 3), (facts["mixed"].effects, facts["mixed"].cyclomatic))
        self.assertEqual(frozenset({"src/exec.ts"}), facts["viaAdapter"].calls)
        self.assertEqual(frozenset({("src/exec.ts", "run")}), m.references)
        self.assertEqual(({"clock": 2}, 3), (facts["Page.tick"].effects, facts["Page.tick"].cyclomatic))
        adapters = rules_table.parse("limit\tmixed-cyclomatic\t3\tjs\nadapter\tjs\tsrc/exec.ts\tprocess\n")
        self.assertEqual((frozenset({"readIt"}), frozenset({"Store.load"})), (facts["collect"].local_calls, facts["Store.check"].local_calls))
        self.assertEqual({("mixed", "src/tool.ts:mixed"): 3, ("mixed", "src/tool.ts:viaAdapter"): 3,
                          ("mixed", "src/tool.ts:Page.tick"): 3, ("mixed", "src/tool.ts:collect"): 3,
                          ("mixed", "src/tool.ts:Store.check"): 3}, kinds(design_lint.mixed_rows(m, adapters)))

    def test_a_js_function_that_only_dispatches_on_a_decided_value_is_no_mixed_row(self) -> None:
        sources = {"src/exec.ts": "export function run(argv: string[]): number { return argv.length; }\n",
                   "src/tool.ts": ("import { run } from './exec';\nimport fs from 'node:fs';\n"
                                   "function plan(p: string): number { return p.length; }\n"
                                   "export function thin(p: string) {\n  const seen = fs.existsSync(p);\n  const verdict = plan(p);\n"
                                   "  switch (verdict) {\n    case 1: return seen;\n    case 2: return 'b';\n    default: return 'c';\n  }\n}\n"
                                   "export function further(p: string) {\n  const seen = fs.existsSync(p);\n  switch (plan(p)) {\n"
                                   "    case 1: if (seen) { return 1; } return 0;\n    case 2: return 2;\n    default: return 3;\n  }\n}\n"
                                   "export function onEffect(p: string) {\n  if (fs.existsSync(p) && p) { return 1; }\n  return 0;\n}\n"
                                   "export function onAdapter(xs: string[]) {\n  const seen = fs.existsSync(xs[0]);\n  switch (run(xs)) {\n"
                                   "    case 1: return seen;\n    case 2: return 2;\n    default: return 3;\n  }\n}\n"
                                   "export function fat(p: string) {\n  const seen = fs.existsSync(p);\n  switch (plan(p)) {\n"
                                   "    case 1: fs.rmSync(p); fs.rmSync(p); return seen;\n    case 2: return 2;\n    default: return 3;\n  }\n}\n"
                                   "export function computed(p: string) {\n  const seen = fs.existsSync(p);\n  switch (plan(p)) {\n"
                                   "    case 1: return seen ? 1 : 0;\n    case 2: return 2;\n    default: return 3;\n  }\n}\n")}
        with tempfile.TemporaryDirectory() as root:
            for path, text in sources.items():
                os.makedirs(os.path.join(root, os.path.dirname(path)), exist_ok=True)
                with open(os.path.join(root, path), "w") as f:
                    f.write(text)
            out = os.path.join(root, "out")
            subprocess.run([os.path.join(SCRIPTS, "js-quality-report"), "--root", root, "--area", "app=src",
                            "--out", out], check=True, stdout=subprocess.DEVNULL)
            m = extractors.read_js(Files.here(), os.path.join(out, "modules.json"), set())["src/tool.ts"]
        facts = {f.name: f for f in m.functions}
        self.assertEqual((DispatchHead("local:plan", 2, ((), (), ()), ("effect:files",)),), facts["thin"].dispatch)
        self.assertEqual(((), (), ("src/exec.ts",)), tuple(tuple(h.call for h in facts[n].dispatch) for n in ("further", "onEffect", "onAdapter")))
        adapters = rules_table.parse("limit\tmixed-cyclomatic\t3\tjs\nadapter\tjs\tsrc/exec.ts\tprocess\n")
        self.assertEqual({("mixed", "src/tool.ts:further"): 4, ("mixed", "src/tool.ts:onEffect"): 3, ("mixed", "src/tool.ts:onAdapter"): 3,
                          ("mixed", "src/tool.ts:fat"): 3, ("mixed", "src/tool.ts:computed"): 4},
                         kinds(design_lint.mixed_rows(m, adapters)))


class TableTest(unittest.TestCase):
    def scala_constant(self, path: str, pattern: str) -> str:
        with open(os.path.join(ROOT, path), encoding="utf-8") as f:
            found = re.search(pattern, f.read())
        self.assertIsNotNone(found, f"{pattern} in {path}")
        return found.group(1) if found else ""

    def test_every_languages_constants_agree_with_the_one_table(self) -> None:
        report = "quality/src/main/scala/quality/QualityReport.scala"
        for kind in ("cognitive", "cyclomatic", "inner-defs", "method-lines"):
            self.assertEqual(RULES.limit(kind), float(self.scala_constant(report, rf'"{kind}" -> (\d+)')), kind)
        self.assertEqual(RULES.limit("file-lines"), float(self.scala_constant(report, r'"file-lines" -> (\d+)')))
        self.assertEqual(RULES.limit("clone-tokens"), float(self.scala_constant("quality/src/main/scala/quality/Clones.scala", r"MinimumTokens = (\d+)")))
        self.assertEqual(RULES.limit("fanout"), float(self.scala_constant("project/Coupling.scala", r"DefaultFanOutLimit = (\d+)")))
        self.assertEqual(RULES.limit("distance") * 100, float(self.scala_constant("project/Coupling.scala", r"DefaultDistanceLimit = (\d+)")))
        # the data guard: the Scala one (project/Coupling.scala, landed 2026-11-26) and this core's share its thresholds
        for kind, constant in (("data-methods", "DataMethodCut"), ("data-decisions", "DataDecisionCut"),
                               ("datafanout", "DefaultDataFanOutLimit"), ("databag", "DefaultDataBagLimit")):
            self.assertEqual(RULES.limit(kind), float(self.scala_constant("project/Coupling.scala", rf"{constant} = (\d+)")), kind)
        import clones  # scripts/py-quality's
        self.assertEqual(RULES.limit("clone-tokens"), clones.MIN_TOKENS)
        self.assertEqual(RULES.limit("clone-tokens"), float(self.scala_constant("scripts/js-quality/clones.js", r"MinTokens = (\d+)")))


class RekeyedOverloadTest(unittest.TestCase):
    def test_an_overload_row_read_finer_is_a_rekey_only_while_the_merged_row_is_gone_and_at_least_as_high(self) -> None:
        def fresh(old: Dict[Tuple[str, str], float], new: Dict[Tuple[str, str], float], key: str) -> bool:
            return design_check.rekeyed_overload("mixed", key, old, new, baseline_ratchet.Renames())
        merged, split = ("mixed", "a.swift:S.use"), ("mixed", "a.swift:S.use(slug)")
        self.assertTrue(fresh({merged: 3.0}, {split: 3.0}, split[1]))
        self.assertFalse(fresh({merged: 3.0}, {split: 4.0}, split[1]))                # a rise is growth
        self.assertFalse(fresh({merged: 3.0}, {merged: 3.0, split: 3.0}, split[1]))   # the merged row still measured
        self.assertFalse(fresh({}, {split: 3.0}, split[1]))                           # no old row: a new finding
        self.assertFalse(fresh({("mixed", "a.swift:S.other"): 3.0}, {("mixed", "a.swift:S.use"): 3.0}, "a.swift:S.use"))


if __name__ == "__main__":
    unittest.main()
