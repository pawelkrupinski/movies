#!/usr/bin/env python3
# script-test-width: 3 (its mutants run 3 at a time, each a node-heavy design_check_test.py run: run-script-tests counts the extra cores)
"""THE GENERAL RULE CORE FAILS CLOSED, proved by mutation (takes_skip_gate_mutation_test.py's model): each mutant below
is the core (scripts/design-rules/) with ONE rule taken out, and design_check_test.py must FAIL against every one -- a
rule whose removal no test notices could silently stop holding a language. A mutant is applied by exact text; a mutant
whose text is not in its file exactly once fails this test too (the core changed: re-aim the mutant). The mutated copy
runs from a scratch directory beside links to the real scripts/ siblings it imports (lib, ci, py-quality, js-quality)."""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from concurrent.futures import ThreadPoolExecutor
from typing import Dict, List, Mapping, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPTS = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(SCRIPTS, "lib"))
from code_tools import js_quality_tools  # noqa: E402
from governor.tool_pool import governed_workers  # noqa: E402  (THE GOVERNED FAN-OUT: the mutants' pool under a governor ticket)
from harness import mutant_verdict  # noqa: E402
import tool_git  # noqa: E402
TEST = os.path.join(HERE, "design_check_test.py")
TABLE = "test/resources/design-rules.tsv"
# name -> (file, exact text in it, what replaces it)
MUTANTS: Dict[str, Tuple[str, str, str]] = {
    "no suffix rule": ("naming.py", 'out.append(("suffix", key, 1))', "pass"),
    "no abbreviation rule": ("naming.py", 'out.append(("abbreviation", key, 1))', "pass"),
    "idioms refused too": ("../lib/rules_table.py", "return set(self.abbreviations) - set(self.idioms)", "return set(self.abbreviations)"),
    "one file's names clash": ("naming.py", "and len({p for _, p in orders.values()}) > 1", ""),
    "effects make no collaborator": ("collaborators.py", "return bool(any(m.effects.values()) or ", "return bool("),
    "no data guard": ("collaborators.py", " or carries_logic(m, rules))", ")"),
    "no closure over users": ("collaborators.py", "                found.add(user)\n", "                pass\n"),
    "fan-out counts data": ("collaborators.py", "return len(m.imports & collaborating)", "return len(m.imports)"),
    "no databag rule": ("collaborators.py", 'out += [("databag",', 'out += [] and [("databag",'),
    "abstractness over every module (V1)": ("packages.py", "members = inside & collaborating", "members = inside"),
    "no layer rule": ("packages.py", "if there is not None and there.rank > here.rank:", "if False:"),
    "no unplaced rule": ("packages.py", 'out.append(("unplaced", source, 1))\n            continue', "continue"),
    "adapters ignored": ("design_lint.py", "kind not in allowed", "True"),
    "files not injected": ("model.py", 'INJECTED_BY_USE = ("files", "storage", "network")', 'INJECTED_BY_USE = ("storage", "network")'),
    "storage not injected": ("model.py", 'INJECTED_BY_USE = ("files", "storage", "network")', 'INJECTED_BY_USE = ("files", "network")'),
    "network not injected": ("model.py", 'INJECTED_BY_USE = ("files", "storage", "network")', 'INJECTED_BY_USE = ("files", "storage")'),
    "no use rows": ("design_lint.py", 'out += [("effect", f"{m.path}:{kind}", direct[kind])', 'out += [] and [("effect", f"{m.path}:{kind}", direct[kind])'),
    "use rows count kinds": ("design_lint.py", 'f"{m.path}:{kind}", direct[kind])', 'f"{m.path}:{kind}", 1)'),
    "python storage not read": ("python_facts.py", '    "storage": ("sqlite3.connect", "dbm.open", "shelve.open", "pymongo.MongoClient"),\n', ""),
    "no state rule": ("design_lint.py", 'out.append(("state", m.path, len(m.state)))', "pass"),
    "a reference is an effect": ("python_facts.py", 'kind and (id(node) in called or kind == "env")', "kind"),
    "an exception class is an effect": ("python_facts.py", 'if name and name.rsplit(".", 1)[-1].endswith(EXCEPTION_SUFFIXES):', "if False:"),
    "the main guard runs at import": ("python_facts.py", "if isinstance(stmt, DEFINITIONS) or is_main_guard(stmt):", "if isinstance(stmt, DEFINITIONS):"),
    "a local shadows nothing": ("python_facts.py", "visible = module - (local_names(fn) - declared)", "visible = module"),
    "an exemption admits any rise": ("../ci/coupling_reasons.py", "    if value > limit:", "    if False:"),
    "an exemption's fall goes unrecorded": ("../ci/coupling_reasons.py", "    if value < limit:", "    if False:"),
    "a loosened limit needs no trailer": ("exemptions.py", "(after is None or after > before)", "False"),
    "no reason lint": ("exemptions.py", 'out += [f"{kind} {key}: {p}" for p in reason(key, why)]', "pass"),
    "js state not read": ("../js-quality/facts.js", "if (name) written.add(name);", ";"),
    "js network not read": ("../js-quality/facts.js", "['network', ['fetch', 'XMLHttpRequest', 'WebSocket', 'EventSource', 'navigator.sendBeacon']],", ""),
    "js storage not read": ("../js-quality/facts.js", "['storage', ['localStorage', 'sessionStorage', 'indexedDB', 'document.cookie']],", ""),
    "js clock not read": ("../js-quality/facts.js", "['clock', ['Date.now', 'performance.now']],", ""),
    "no optional-boolean rule": ("optional_booleans.py", "return [(KIND, m.path, m.optional_booleans) for m in modules if m.optional_booleans]", "return []"),
    "swift optional boolean not read": ("optional_booleans.py", "|\\bOptional\\s*<\\s*Bool\\s*>", ""),
    "kotlin optional boolean not read": ("optional_booleans.py", "return len(KOTLIN_OPTIONAL_BOOLEAN.findall(code_of(text)))", "return 0"),
    "scala comments are code": ("optional_booleans.py", "    return SCALA_NOT_CODE.sub(\" \", text)", "    return text"),
    "python Optional[bool] not read": ("optional_booleans.py", "        return has_bool(subscript_members(node))", "        return False"),
    "js optional boolean not read": ("../js-quality/facts.js", "if (kinds.includes('TSBooleanKeyword') && kinds.some((k) => absent.has(k))) count += 1;", ";"),
    "no mixed rule": ("design_lint.py", "        out += mixed_rows(m, rules, shared, reach, reaching_globals)\n", ""),
    "an adapter's global call is no effect": ("design_lint.py", "frozenset(shared[n] for n in f.global_calls if n in shared)", "frozenset()"),
    "a global call at load is no import-io": ("design_lint.py", "sum(n for name, n in m.global_calls_at_load.items() if name in shared)", "0"),
    "a head on an adapter's global dispatches": ("design_lint.py", "resolved_global(call, shared, reaching_globals)", "call"),
    "other files' globals not followed": ("design_lint.py", " + [(owner[n], n) for n in f.global_calls if n in owner]", ""),
    "imported calls not followed": ("design_lint.py", "\n            + [(c.rsplit(\"#\", 1)[0], c.rsplit(\"#\", 1)[1]) for c in f.import_calls]", ""),
    "a reaching global is no effect": ("design_lint.py", 'candidate.startswith(("effect:", "reach:"))', 'candidate.startswith("effect:")'),
    "js imported calls not read": ("../js-quality/facts.js", "if (imported) here.importCalls.add(imported);", ";"),
    "a shadowed global is an adapter's": ("../js-quality/facts.js", " && !scopes.some((s) => s.has(name));", ";"),
    "adapter calls are no effect": ("design_lint.py", " or any(into_adapter(c, adapters) for c in f.calls)", ""),
    "an adapter's trailing name not matched": ("design_lint.py", ' or a.endswith("." + p)', ""),
    "adapter modules held too": ("design_lint.py", "    if is_adapter(m, rules):\n        return []", "    pass"),
    "composition roots held": ("design_lint.py", "f.name not in COMPOSITION_ROOTS and ", ""),
    "mixed ignores the limit": ("design_lint.py", " and decisions >= limit", ""),
    "a fat arm dispatches": ("design_lint.py", "all(sum(map(is_effect, arm)) <= 1 for arm in head.arms)", "True"),
    "IO between heads dispatches": ("design_lint.py", "\n                and not (index and any(map(is_effect, head.before))))", ")"),
    "a local helper's IO decides": ("design_lint.py", "return candidate[len(\"local:\"):] in effectful_locals", "return False"),
    "same-file calls not followed": ("design_lint.py", "                found.add(caller)\n", "                pass\n"),
    "a bare call skips enclosing defs": ("python_facts.py", 'return (*(f"{scope}.{head.id}" for scope in reversed(scopes)), head.id)', "return (head.id,)"),
    "self calls not resolved": ("python_facts.py", 'receiver = owner if head.value.id in ("self", "cls") and owner else head.value.id', "receiver = head.value.id"),
    "a bare call may name a method": ("python_facts.py", "visit(child, f\"{prefix}{child.name}.\", scopes, prefix + child.name)", "visit(child, f\"{prefix}{child.name}.\", (*scopes, prefix + child.name), prefix + child.name)"),
    "a guarded case dispatches": ("python_facts.py", " or any(c.guard is not None for c in cases)", ""),
    "an arm's computation is straight": ("python_facts.py", "    return all(map(plain, body))", "    return True"),
    "a js arm's computation is straight": ("../js-quality/facts.js", "    default: return false;\n  }\n}\n\nconst containsFunction",
                                           "    default: return true;\n  }\n}\n\nconst containsFunction"),
    "nested defs folded in": ("python_facts.py", "if not isinstance(node, (*FUNCTIONS, ast.ClassDef)):", "if True:"),
    "boolean operators no decision": ("python_facts.py", "    return count + sum(len(n.values) - 1 for n in nodes if isinstance(n, ast.BoolOp))", "    return count"),
    "python adapter calls not read": ("python_facts.py", "return frozenset(name for name in found if name)", "return frozenset()"),
    "js function effects not read": ("../js-quality/facts.js", "if (effect) here.effects[effect] = (here.effects[effect] || 0) + 1;", ";"),
    "js adapter calls not read": ("../js-quality/facts.js", "if (bound && bound.module) here.calls.add(bound.module);", ";"),
    "js decisions not counted": ("../js-quality/facts.js", "here.cyclomatic += decisionsAt(node);", ";"),
    "split credits any collaborator": ("splits.py", 'out = [f"{importer} gained {other}, no piece of {x}" for other in sorted(gained - set(pieces))]', "out: List[str] = []"),
    "split credits names x never held": ("splits.py", "foreign = read_from(after, piece) - (moved & read_from(before, x))", "foreign: Set[str] = set()"),
    "split excuses any kind": ("splits.py", 'if kind != "fanout":', "if False:"),
    "split credits names the importer never read from x": ("splits.py", "- (moved & read_from(before, x))", "- moved"),
    "split takes a piece it cannot find": ("splits.py", "if x is None or None in pieces:", "if x is None:"),
    "split ignores the rise count": ("splits.py", "if fanout[1] - fanout[0] > len(gained & set(pieces)):", "if False:"),
    "python references not read": ("python_facts.py", "out.update((\".\".join(parts[:i]), parts[i]) for i in range(1, len(parts)))", "pass"),
    "js references not read": ("../js-quality/facts.js", "if (name) found.add(JSON.stringify([bound.module, name]));", ";"),
}


def scratch_core(root: str) -> str:
    """A copy of scripts/design-rules, scripts/lib, scripts/js-quality and scripts/ci (the mutable ones: coupling_reasons.py
    holds the exception limits) beside links to the rest."""
    scripts = os.path.join(root, "scripts")
    os.makedirs(scripts)
    for name in ("design-rules", "lib", "js-quality", "ci"):
        shutil.copytree(os.path.join(SCRIPTS, name), os.path.join(scripts, name), ignore=shutil.ignore_patterns("node_modules", "__pycache__"))
    for name in ("py-quality", "js-quality-report", "js_quality_report.py"):
        os.symlink(os.path.join(SCRIPTS, name), os.path.join(scripts, name))
    os.makedirs(os.path.join(root, "test", "resources"))  # the rules table report.js reads beside its checkout
    shutil.copy(os.path.join(os.path.dirname(SCRIPTS), TABLE), os.path.join(root, TABLE))
    return os.path.join(scripts, "design-rules")


def mutate(core: str, path: str, old: str, new: str) -> None:
    full = os.path.normpath(os.path.join(core, path))
    with open(full, encoding="utf-8") as f:
        text = f.read()
    if text.count(old) != 1:
        raise AssertionError(f"mutant text not in {path} exactly once: {old!r}")
    with open(full, "w", encoding="utf-8") as f:
        f.write(text.replace(old, new))


def run_test(core: str, environ: Mapping[str, str] = os.environ) -> Tuple[int, str]:
    env = {**environ, "DESIGN_RULES_UNDER_TEST": core}
    done = subprocess.run([sys.executable, TEST, "-f"], env=env, capture_output=True, text=True, timeout=600)
    return done.returncode, done.stdout + done.stderr


def mutant_run(name: str) -> Tuple[int, str]:
    """design_check_test.py's run (-f: its first failure ends it) against a scratch core with the mutant `name` applied."""
    path, old, new = MUTANTS[name]
    with tempfile.TemporaryDirectory() as root:
        core = scratch_core(root)
        mutate(core, path, old, new)
        return run_test(core)


class DesignCheckMutationTest(unittest.TestCase):
    def test_the_core_test_fails_against_every_mutant(self) -> None:
        js_here = js_quality_tools.ready(os.path.join(SCRIPTS, "js-quality-report"), tool_git.shared_runner(), os.environ)
        # only the JS extractor's test catches a .js mutant, and that test needs the JS tools (skipped here without them)
        names: List[str] = [name for name, (path, _, _) in MUTANTS.items() if js_here or not path.endswith(".js")]
        # each mutant's run is independent (a scratch core of its own): 3 at a time, as the width line above charges --
        # one after another they took 316 s, past the precheck's 300 s scripttests bound (2026-12-12)
        with governed_workers("mutation-tests", 3) as width, ThreadPoolExecutor(max_workers=width) as pool:
            results = dict(zip(names, pool.map(mutant_run, names)))
        # a run that skipped its JS leg (node, npm gone when the child looked) is no verdict, never a survivor
        survivors = [name for name, (rc, out) in results.items()
                     if mutant_verdict.survived(name, rc, out, skips_allowed=not js_here)]
        self.assertEqual([], survivors, "mutants design_check_test.py does not catch")

    def test_a_run_whose_js_leg_was_skipped_is_no_verdict_not_a_survivor(self) -> None:
        with tempfile.TemporaryDirectory() as root, tempfile.TemporaryDirectory() as no_tools:
            rc, out = run_test(scratch_core(root), {**os.environ, "PATH": no_tools})  # no node: the child skips its JS leg
        self.assertEqual(0, rc, out)
        with self.assertRaisesRegex(mutant_verdict.UnjudgedMutant, "skipped"):
            mutant_verdict.survived("js clock not read", rc, out)

    def test_where_node_is_missing_no_mutant_reads_as_survived(self) -> None:
        # the --linux container has node and no npm tools: every mutant only the JS leg catches (a .js file's, however it
        # is named) is left out, and no other one survives on the skipped leg's account
        with tempfile.TemporaryDirectory() as bin_dir:
            os.symlink(sys.executable, os.path.join(bin_dir, "python3"))
            os.symlink(shutil.which("git") or "/usr/bin/git", os.path.join(bin_dir, "git"))
            # scripts/jvm-gate, which sizes the mutants' pool, finds its own directory with dirname
            os.symlink(shutil.which("dirname") or "/usr/bin/dirname", os.path.join(bin_dir, "dirname"))
            done = subprocess.run([sys.executable, __file__, "DesignCheckMutationTest.test_the_core_test_fails_against_every_mutant"],
                                  env={**os.environ, "PATH": bin_dir}, capture_output=True, text=True, timeout=600)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)

    def test_the_core_test_passes_against_the_unmutated_copy(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            rc, out = run_test(scratch_core(root))
        self.assertEqual(0, rc, out)


if __name__ == "__main__":
    unittest.main()
