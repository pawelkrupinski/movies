#!/usr/bin/env python3
"""THE SWIFT AND KOTLIN EXTRACTOR (mobile_facts.py) through the general rules: for each rule the design lint holds over them
-- effects outside an adapter, state, import-time IO, `mixed`, fan-out, names -- a shape that must count and its twin that
must not (a false positive gets its pair here first)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import collaborators  # noqa: E402
import design_lint  # noqa: E402
import mobile_facts  # noqa: E402
import mobile_overloads  # noqa: E402
import naming  # noqa: E402
import rules_table  # noqa: E402
from model import Module  # noqa: E402

RULES = rules_table.parse("\n".join([
    "limit\tfanout\t2\tswift kotlin", "limit\tmixed-cyclomatic\t3\tswift kotlin",
    "adapter\tswift\tapp/Store.swift\tstorage", "adapter\tkotlin\tapp/Cache.kt\tfiles", "suffix\tManager"]))


def swift(**texts: str) -> Dict[str, Module]:
    return mobile_facts.modules("swift", {f"app/{name}.swift": text for name, text in texts.items()})


def kotlin(**texts: str) -> Dict[str, Module]:
    return mobile_facts.modules("kotlin", {f"app/{name}.kt": text for name, text in texts.items()})


def lint(modules: Dict[str, Module]) -> Dict[Tuple[str, str], float]:
    return {(kind, key): value for kind, key, value in design_lint.rows(modules.values(), RULES)}


class EffectsTest(unittest.TestCase):
    def test_a_platform_call_is_an_effect_and_a_declared_type_use_or_a_comment_is_not(self) -> None:
        m = swift(Client="final class Client {\n  let session: URLSession\n  // URLSession.shared\n"
                         "  init(session: URLSession) { self.session = session }\n"
                         "  func fetch() async { _ = try? await URLSession.shared.data(from: url) }\n}\n")["app/Client.swift"]
        self.assertEqual({"network": 1}, m.effects)
        self.assertEqual({("effect", "app/Client.swift:network"): 1}, lint({"app/Client.swift": m}))

    def test_a_kotlin_store_call_counts_and_a_parameter_named_like_one_does_not(self) -> None:
        m = kotlin(Prefs="class Prefs(private val context: Context, cacheDir: File) {\n"
                         "  private val store = context.getSharedPreferences(\"p\", 0)\n"
                         "  fun dir() = context.cacheDir\n}\n")["app/Prefs.kt"]
        self.assertEqual({"storage": 1, "files": 1}, m.effects)

    def test_every_swift_file_reading_initialiser_is_a_files_effect_and_a_comment_string_or_describing_is_not(self) -> None:
        for call in ("String(contentsOf: url, encoding: .utf8)", "String(contentsOfFile: path)", "NSString(contentsOfFile: p)",
                     "Data(contentsOf: url)", "Data(contentsOfFile: p)", "NSData(contentsOf: url)",
                     "NSDictionary(contentsOf: url)", "FileHandle(forReadingFrom: url)", "FileHandle(forReadingAtPath: p)",
                     "data.write(toFile: p)"):
            m = swift(Reader=f"final class Reader {{\n  func read() {{ _ = try? {call} }}\n}}\n")["app/Reader.swift"]
            self.assertEqual({"files": 1}, m.effects, call)
        twin = swift(Reader="final class Reader {\n  // String(contentsOf: url)\n"
                            "  let doc = \"Data(contentsOf: url)\"\n"
                            "  func read(x: Int) -> String { String(describing: x) }\n}\n")["app/Reader.swift"]
        self.assertEqual({}, twin.effects)

    def test_every_kotlin_file_reading_form_is_a_files_effect_and_a_comment_or_string_is_not(self) -> None:
        for call in ("f.readText()", "f.readBytes()", "f.readLines()", "f.useLines { }", "f.bufferedReader()",
                     "f.inputStream()", "FileReader(f)", "f.appendText(\"x\")"):
            m = kotlin(Reader=f"class Reader {{\n  fun read(f: Any) = {call}\n}}\n")["app/Reader.kt"]
            self.assertEqual({"files": 1}, m.effects, call)
        twin = kotlin(Reader="class Reader {\n  // f.readText()\n  val s = \"f.bufferedReader()\"\n}\n")["app/Reader.kt"]
        self.assertEqual({}, twin.effects)

    def test_an_adapter_rows_effect_is_its_own(self) -> None:
        found = swift(Store="final class Store {\n  func save() { UserDefaults.standard.set(1, forKey: \"k\") }\n}\n")
        self.assertEqual({}, lint(found))


class StateTest(unittest.TestCase):
    def test_a_static_or_global_or_object_var_is_state_and_a_computed_or_instance_one_is_not(self) -> None:
        stored = swift(Cache="var hits = 0\nenum Cache {\n  static var table = [String: Int]()\n"
                             "  static var size: Int { table.count }\n}\nstruct Row { var name = \"\" }\n")
        self.assertEqual(("hits", "table"), stored["app/Cache.swift"].state)
        held = kotlin(Registry="object Registry {\n  var count = 0\n  val names = listOf(\"a\")\n}\n"
                               "class Counter {\n  var n = 0\n  companion object { var made = 0 }\n}\n")
        self.assertEqual(("count", "made"), held["app/Registry.kt"].state)


class ImportIoTest(unittest.TestCase):
    def test_a_top_level_initialiser_runs_at_load_and_a_default_argument_does_not(self) -> None:
        m = kotlin(Clock="val started = System.currentTimeMillis()\n"
                         "fun age(now: Long = System.currentTimeMillis()): Long = now - started\n")["app/Clock.kt"]
        self.assertEqual(1, m.import_io)
        self.assertEqual(["age"], [f.name for f in m.functions])

    def test_a_delegated_property_defers_its_work_to_the_first_read(self) -> None:
        delegated = kotlin(Prefs="private val Context.dataStore by preferencesDataStore(name = \"prefs\")\n")["app/Prefs.kt"]
        eager = kotlin(Prefs="private val dataStore = preferencesDataStore(name = \"prefs\")\n")["app/Prefs.kt"]
        self.assertEqual((0, 1), (delegated.import_io, eager.import_io))


class MixedTest(unittest.TestCase):
    def test_an_effect_with_two_decisions_is_mixed_and_a_pure_decision_is_not(self) -> None:
        found = swift(Gate="struct Gate {\n  func open(a: Bool, b: Bool) -> Bool {\n"
                           "    if a && b { return ProcessInfo.processInfo.environment[\"X\"] != nil }\n    return false\n  }\n"
                           "  func pure(a: Bool, b: Bool) -> Bool {\n    if a && b { return true }\n    return false\n  }\n}\n")
        self.assertEqual(3, lint(found)[("mixed", "app/Gate.swift:Gate.open")])
        self.assertNotIn(("mixed", "app/Gate.swift:Gate.pure"), lint(found))

    def test_a_switch_dispatching_one_effect_an_arm_is_no_decision_and_one_deciding_in_an_arm_is(self) -> None:
        def label(arm: str) -> str:
            return ("enum Sort {\n  case a, b, c\n  var label: String {\n    switch self {\n"
                    f"    case .a: {arm}\n    case .b: return text(\"b\")\n    default: return text(\"c\")\n    }}\n  }}\n}}\n"
                    "func text(_ key: String) -> String { Bundle.main.localizedString(forKey: key, value: nil, table: nil) }\n")
        self.assertNotIn(("mixed", "app/Sort.swift:Sort.label"), lint(swift(Sort=label("return text(\"a\")"))))
        self.assertIn(("mixed", "app/Sort.swift:Sort.label"), lint(swift(Sort=label("return flag ? text(\"a\") : \"\""))))

    def test_a_kotlin_when_and_a_call_into_an_adapter_count(self) -> None:
        found = kotlin(Cache="class Cache(private val dir: File) {\n  fun read() = dir.readText()\n}\n",
                       Repo="class Repo(private val cache: Cache) {\n  fun load(k: Int): String {\n"
                            "    val c = Cache(File(\"x\"))\n    return when {\n      k > 1 -> c.read()\n      k > 0 -> \"\"\n"
                            "      else -> \"none\"\n    }\n  }\n}\n")
        self.assertEqual({("effect", "app/Repo.kt:files"): 1, ("mixed", "app/Repo.kt:Repo.load"): 3}, lint(found))

    def test_a_call_on_a_value_typed_as_an_adapters_protocol_is_an_effect_and_one_on_its_files_value_type_is_not(self) -> None:
        found = swift(Store="protocol Saving { func save() }\n"
                            "final class Store: Saving {\n  func save() { UserDefaults.standard.set(1, forKey: \"k\") }\n}\n"
                            "struct Snapshot {\n  let n: Int\n  func label() -> String { \"\\(n)\" }\n}\n",
                      Sync="final class Sync {\n  private let store: Saving\n  private let snapshot: Snapshot\n"
                           "  init(store: Saving, snapshot: Snapshot) { self.store = store; self.snapshot = snapshot }\n"
                           "  func push(a: Bool, b: Bool) { if a && b { self.store.save() } }\n"
                           "  func show(a: Bool, b: Bool) -> String { if a && b { return snapshot.label() }; return \"\" }\n}\n")
        self.assertEqual({("mixed", "app/Sync.swift:Sync.push"): 3}, lint(found))

    def test_a_kotlin_call_through_an_injected_client_reaching_a_platform_type_is_an_effect_and_one_on_a_data_class_is_not(self) -> None:
        found = kotlin(Client="interface Client {\n  suspend fun fetch(): String\n}\n"
                              "class HttpClient(private val http: OkHttpClient) : Client {\n"
                              "  override suspend fun fetch(): String = http.newCall(request).execute().body.string()\n}\n"
                              "data class Page(val n: Int) {\n  fun label(): String = \"x\"\n}\n",
                       Sync="class Sync(private val client: Client, private val page: Page) {\n"
                            "  suspend fun pull(k: Int): String {\n    return when {\n      k > 1 -> client.fetch()\n"
                            "      k > 0 -> \"\"\n      else -> \"none\"\n    }\n  }\n"
                            "  fun show(k: Int): String {\n    return when {\n      k > 1 -> page.label()\n"
                            "      k > 0 -> \"\"\n      else -> \"none\"\n    }\n  }\n}\n")
        self.assertEqual({("mixed", "app/Sync.kt:Sync.pull"): 3}, lint(found))


    def test_a_member_call_named_like_an_own_function_is_one_effect_and_no_call_of_it(self) -> None:
        # `client.hide(` is the client's `hide`, not the class's own: one effect an arm, so the `when` only dispatches.
        def sync(call: str) -> str:
            return ("class Sync(private val client: Client) {\n  fun hide(t: String) = send(Op.Hide(t))\n"
                    "  suspend fun send(op: Op): String = when (op) {\n"
                    f"    is Op.Hide -> {call}\n    is Op.Unhide -> client.unhide(op.t)\n    Op.Clear -> client.clear()\n  }}\n}}\n")
        client = ("interface Client {\n  suspend fun hide(t: String): String\n}\n"
                  "class HttpClient(private val http: OkHttpClient) : Client {\n"
                  "  override suspend fun hide(t: String): String = http.newCall(request).execute().body.string()\n}\n")
        self.assertNotIn(("mixed", "app/Sync.kt:Sync.send"), lint(kotlin(Client=client, Sync=sync("client.hide(op.t)"))))
        self.assertIn(("mixed", "app/Sync.kt:Sync.send"), lint(kotlin(Client=client, Sync=sync("client.hide(op.t) + client.clear()"))))

    def test_a_call_through_a_store_reaching_several_kinds_is_one_effect_of_its_arm(self) -> None:
        # `store.save(` reaches the store's storage and its network, but an arm calling it once still only dispatches.
        def sync(arm: str) -> str:
            return ("final class Sync {\n  private let store: Store\n  init(store: Store) { self.store = store }\n"
                    "  func write(_ kept: Kept) {\n    switch kept {\n"
                    f"    case .yes(let n):\n      {arm}\n    case .no:\n      store.clear()\n    }}\n  }}\n}}\n")
        store = ("final class Store {\n  func save(_ n: Int) { UserDefaults.standard.set(n, forKey: \"k\") }\n"
                 "  func clear() { _ = URLSession.shared }\n}\nenum Kept { case yes(Int), no }\n")
        self.assertNotIn(("mixed", "app/Sync.swift:Sync.write"), lint(swift(Store=store, Sync=sync("store.save(n)"))))
        self.assertIn(("mixed", "app/Sync.swift:Sync.write"), lint(swift(Store=store, Sync=sync("store.save(n); store.clear()"))))

    def test_overloads_are_judged_apart_each_by_its_own_signature_and_an_overloaded_call_reaches_the_union(self) -> None:
        # CityGate's pure wiring overload shares a name with its stateful one: only the one performing the effect is mixed.
        def gate(wiring: str, stateful: str) -> str:
            return (f"@Composable\nfun CityGate(onPick: (String) -> Unit) {{\n{wiring}\n}}\n"
                    f"@Composable\nfun CityGate(prefs: Prefs, onPick: (String) -> Unit) {{\n{stateful}\n}}\n")
        decisions = "  if (a && b || c) { onPick(\"x\") }"
        effect = "  File(\"x\").readText()"
        self.assertEqual({}, {k: v for k, v in lint(kotlin(Gate=gate(decisions, effect))).items() if k[0] == "mixed"})
        self.assertEqual({("mixed", "app/Gate.kt:CityGate(prefs,onPick)"): 4},
                         {k: v for k, v in lint(kotlin(Gate=gate(effect, decisions + "\n" + effect))).items() if k[0] == "mixed"})
        # a Swift pair told apart by labels; a call of the name reaches whichever overload does IO (the union)
        def loader(caller: str) -> str:
            return ("struct Loader {\n  func load(_ id: Int) -> Int { id }\n"
                    "  func load(id: Int, now: Date) -> Int { Date().timeIntervalSince1970 > 0 ? id : 0 }\n"
                    f"  func run(a: Bool, b: Bool) -> Int {{\n    {caller}\n  }}\n}}\n")
        found = lint(swift(Loader=loader("if a && b { return load(1) }; return 0")))
        self.assertNotIn(("mixed", "app/Loader.swift:Loader.load(_)"), found)
        self.assertEqual(3, found[("mixed", "app/Loader.swift:Loader.run")])
        self.assertNotIn(("mixed", "app/Loader.swift:Loader.load"), found)

    def test_a_name_declared_once_keeps_its_plain_key_and_two_types_methods_of_one_name_stay_apart(self) -> None:
        found = swift(Two="struct A {\n  func go(a: Bool, b: Bool) { if a && b { _ = Date() } }\n}\n"
                          "struct B {\n  func go(a: Bool, b: Bool) -> Bool { a && b }\n}\n")
        self.assertEqual({("mixed", "app/Two.swift:A.go"): 3}, {k: v for k, v in lint(found).items() if k[0] == "mixed"})


    def test_a_swift_argument_label_for_and_a_compiler_directive_if_are_no_decisions_and_a_for_loop_and_an_if_are(self) -> None:
        def tidy(body: str) -> str:
            return ("final class Tidy {\n  func run(a: Bool, session: Net) async {\n    _ = Date()\n"
                    f"{body}\n  }}\n}}\n")
        labels = "    _ = try? await session.data(for: req)\n    try? await Task.sleep(for: d)\n    forget(for: base)\n"
        directive = "    #if DEBUG\n    print(1)\n    #endif\n"
        for twin in (labels, directive):
            self.assertEqual({}, {k: v for k, v in lint(swift(Tidy=tidy(twin))).items() if k[0] == "mixed"}, twin)
        for counted, body in ((3, "    for x in xs { print(x) }\n    if a { print(1) }\n"),
                              (3, "    guard a else { return }\n    if let y = z { print(y) }\n")):
            self.assertEqual({("mixed", "app/Tidy.swift:Tidy.run"): counted},
                             {k: v for k, v in lint(swift(Tidy=tidy(body))).items() if k[0] == "mixed"}, body)

    def test_a_call_through_a_value_reaches_only_the_effects_of_the_member_called_and_a_static_reader_is_an_effect_where_called(self) -> None:
        launch = ("struct Launch {\n  let variables: [String: String]\n"
                  "  func isOn(_ n: String) -> Bool { variables[n] == \"1\" }\n"
                  "  static func read() -> Launch {\n    let e = ProcessInfo.processInfo.environment\n    return Launch(variables: e)\n  }\n}\n")
        def app(call: str) -> str:
            return ("final class App {\n  private let launch: Launch\n  init(launch: Launch) { self.launch = launch }\n"
                    f"  func go(a: Bool, b: Bool) {{\n    if a && b {{ _ = {call} }}\n  }}\n}}\n")
        self.assertNotIn(("mixed", "app/App.swift:App.go"), lint(swift(Launch=launch, App=app("launch.isOn(\"X\")"))))
        self.assertEqual(3, lint(swift(Launch=launch, App=app("Launch.read()")))[("mixed", "app/App.swift:App.go")])


class OverloadKeysTest(unittest.TestCase):
    def test_a_name_declared_once_keeps_its_key_and_overloads_take_labels_then_types_then_an_order(self) -> None:
        keyed = mobile_overloads.keyed
        self.assertEqual(["T.a", "T.b"], keyed("swift", ["T.a", "T.b"], [("x: Int",), ()]))
        self.assertEqual(["T.f(_)", "T.f(id,now)"], keyed("swift", ["T.f", "T.f"], [("_ id: Int",), ("id: Int", "now: Date")]))
        self.assertEqual(["T.f(Int)", "T.f(String)"], keyed("swift", ["T.f", "T.f"], [("_ id: Int",), ("_ id: String",)]))
        self.assertEqual(["T.f(Int)#1", "T.f(Int)#2"], keyed("kotlin", ["T.f", "T.f"], [("id: Int",), ("id: Int",)]))


class FanoutAndNamesTest(unittest.TestCase):
    def test_fan_out_counts_collaborator_files_and_not_data_ones(self) -> None:
        found = swift(A="final class A { func f() { print(1) } }\n", B="final class B { func f() { print(2) } }\n",
                      C="final class C { func f() { print(3) } }\n", D="struct D { let x: Int }\n",
                      View="struct View {\n  let a: A\n  let b: B\n  let d: D\n}\n",
                      Wide="struct Wide {\n  let a: A\n  let b: B\n  let c: C\n}\n")
        collaborating = collaborators.collaborators(found, RULES)
        self.assertEqual(2, collaborators.fanout(found["app/View.swift"], collaborating))
        self.assertEqual(3, collaborators.fanout(found["app/Wide.swift"], collaborating))

    def test_top_level_types_carry_their_public_functions_and_an_extension_or_nested_type_is_none(self) -> None:
        m = kotlin(SessionManager="class SessionManager {\n  fun open() {}\n  private fun close() {}\n"
                                  "  class Inner { fun x() {} }\n}\n")["app/SessionManager.kt"]
        self.assertEqual([("type", "SessionManager", 2)], [(n.kind, n.name, n.public_defs) for n in m.names if n.kind == "type"])
        self.assertIn(("suffix", "app/SessionManager.kt:SessionManager", 1), naming.rows([m], RULES))
        ext = swift(More="extension String {\n  func shout() -> String { uppercased() }\n}\n")["app/More.swift"]
        self.assertEqual(["shout"], [n.name for n in ext.names])

    def test_two_types_of_one_directory_named_with_the_same_words_in_another_order_are_a_permutation(self) -> None:
        found = swift(PruneSweep="final class PruneSweep {}\n", SweepPrune="final class SweepPrune {}\n")
        self.assertEqual({("swift", "app"): {"PruneSweep": "app/PruneSweep.swift", "SweepPrune": "app/SweepPrune.swift"}},
                         naming.permutations(found.values()))


if __name__ == "__main__":
    unittest.main()
