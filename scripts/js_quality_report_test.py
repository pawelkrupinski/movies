#!/usr/bin/env python3
# script-test-width: 3 (node-heavy: its JS extractor / report.js bursts of short-lived node processes; run-script-tests counts the extra cores)
"""scripts/js-quality-report, black-box (cli_harness): its own command line -- where the pinned tools live, which report.js run
(the library's) and which gate each mode makes, the usage errors -- against a fake node; then the pieces only movies measures, over a
fixture checkout with the pinned tools: `--extra-rows` finds a Twirl template's inline script as the production JS it is, and the
families of implementations. The tools' install, the measures themselves and the gate's verdicts are the library's tests' (test_js_report_measures,
test_js_gate_verdicts, test_quality_languages). The end-to-end leg runs where the tools are installed or npm can install them -- not in
run-script-tests' --linux container, which has node but no npm.
Run: python3 scripts/js_quality_report_test.py"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import sys
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from code_tools import js_quality_tools  # noqa: E402
import tool_git  # noqa: E402

ROOT = cli_harness.ROOT
TOOLS = os.path.join(ROOT, "scripts", "js-quality")  # the areas files
LIBRARY_NODE = os.path.join(ROOT, "vendor", "ratchets", "node", "js-quality")  # the library's report.js and its manifests
TOOL = cli_harness.tool_path("scripts/js_quality_report.py", "scripts/js-quality-report")
# What the tool itself runs on, linked into a PATH of its own so a case can leave out node or npm
SANDBOX_TOOLS = "bash sh env cat git cut dirname mktemp rm mkdir cp mv sed python3".split()


def lock_key() -> str:
    """`cat package.json package-lock.json | git hash-object --stdin`, its first 16 hex digits."""
    data = b""
    for name in ("package.json", "package-lock.json"):
        with open(os.path.join(LIBRARY_NODE, name), "rb") as f:
            data += f.read()
    return hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest()[:16]


LIMITS = "".join(f"limit\t{kind}\t{value}\n" for kind, value in (
    ("clone-tokens", 50), ("cognitive", 10), ("copies", 0), ("cycle", 0), ("cyclomatic", 10), ("distance", 0.2),
    ("fanout", 9), ("file-lines", 500), ("inner-defs", 2), ("method-lines", 50), ("family", 20), ("family-clones", 0),
    ("family-concepts", 0), ("family-bypass", 0), ("family-over-limit", 0), ("family-drift", 0), ("parameters", 6), ("swallowed-error", 0),
    ("partial-call", 0), ("string-id", 0), ("boolean-parameter", 0), ("default-boolean", 0), ("magic-duration", 0),
    ("suppress-warnings", 0), ("loop-query", 0), ("hand-json", 0)))
PAST = "cognitive\tweb/src/main/assets/js/a.js:f\t14\n"

# A fake node: logs its argv, cwd and the two variables report.js reads, and plays report.js's part where asked (and
# family_facts.js's: no type read)
FAKE_NODE = r'''
import json, os
if argv[:1] == ["--version"]:  # the library's toolchain asks the machine for node before it runs one
    print("v0")
    exit(0)
with open(os.environ["FAKE_NODE_LOG"], "a") as f:
    f.write(json.dumps({"argv": argv, "cwd": os.getcwd(), "modules": os.environ.get("JS_QUALITY_NODE_MODULES"),
                        "node_path": os.environ.get("NODE_PATH")}) + "\n")
if "--out" in argv and argv[argv.index("--out") + 1].endswith(".json"):
    with open(argv[argv.index("--out") + 1], "w") as f:
        f.write("{}")
elif "--out" in argv:
    out_dir = argv[argv.index("--out") + 1]
    os.makedirs(out_dir, exist_ok=True)
    with open(os.path.join(out_dir, "over-limit.tsv"), "w") as f:
        f.write(os.environ.get("FAKE_OVER_LIMIT", ""))
    with open(os.path.join(out_dir, "modules.json"), "w") as f:
        f.write("[]")
    with open(os.path.join(out_dir, "report.md"), "w") as f:
        f.write("report of " + " ".join(argv[1:]) + "\n")
exit(int(os.environ.get("FAKE_NODE_EXIT", "0")))
'''


def node_argv(run: Dict[str, object]) -> List[str]:
    argv = run["argv"]
    assert isinstance(argv, list)
    return [str(arg) for arg in argv]  # pyright: ignore[reportUnknownVariableType, reportUnknownArgumentType]


class CommandLineTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        self.cache = self.path("cache")
        self.installed = os.path.join(self.cache, "js-quality", lock_key())
        self.fakes.program("node", FAKE_NODE)

    def install_tools(self) -> None:
        eslint = os.path.join(self.installed, "node_modules", ".bin", "eslint")
        os.makedirs(os.path.dirname(eslint))
        with open(eslint, "w") as f:
            f.write("#!/bin/sh\n")
        os.chmod(eslint, 0o755)

    def tool_env(self, **extra: str) -> Dict[str, str]:
        return {"RATCHETS_TOOL_CACHE": self.cache, "FAKE_NODE_LOG": self.path("node.log"), **extra}

    def node_runs(self) -> List[Dict[str, object]]:
        if not os.path.exists(self.path("node.log")):
            return []
        with open(self.path("node.log")) as f:
            return [run for run in map(json.loads, f) if node_argv(run)[:1] != ["--version"] and not node_argv(run)[0].endswith("/npm")]  # the machine probes are no run

    def sandbox_path(self) -> str:
        """A PATH holding only what the tool runs on, without node or npm (the fakes' directory comes first)."""
        sandbox = self.path("sandbox-bin")
        os.makedirs(sandbox)
        for name in SANDBOX_TOOLS:
            found = shutil.which(name)
            if found:
                os.symlink(found, os.path.join(sandbox, name))
        return sandbox

    def test_the_tools_live_outside_the_checkout_under_the_cache_keyed_by_the_lock(self) -> None:
        home = self.path("home")
        done = self.run_tool("--tools-dir", env={"HOME": home, "RATCHETS_TOOL_CACHE": None, "XDG_CACHE_HOME": None})
        self.assertEqual((0, f"{home}/.cache/ratchets/js-quality/{lock_key()}\n"), (done.code, done.stdout))
        self.assertFalse(done.stdout.startswith(ROOT + "/"))
        self.assertRegex(lock_key(), r"^[0-9a-f]{16}$")
        self.assertEqual([], self.node_runs(), "--tools-dir runs nothing")

    def test_ratchets_tool_cache_moves_them_and_xdg_cache_home_moves_the_default(self) -> None:
        moved = self.run_tool("--tools-dir", env={"RATCHETS_TOOL_CACHE": self.path("c")})
        self.assertEqual(f"{self.path('c')}/js-quality/{lock_key()}\n", moved.stdout)
        xdg = self.run_tool("--tools-dir", env={"RATCHETS_TOOL_CACHE": None, "XDG_CACHE_HOME": self.path("x")})
        self.assertEqual(f"{self.path('x')}/ratchets/js-quality/{lock_key()}\n", xdg.stdout)

    def test_the_pre_push_hook_installs_no_js_quality_tools_in_the_tree(self) -> None:
        # the check is Python's since the hook's stage 4 (scripts/lib/pre_push_hook/checks/pre_push_light.py)
        with open(os.path.join(ROOT, "scripts", "lib", "pre_push_hook", "checks", "pre_push_light.py")) as f:
            hook = f.read()
        body = re.search(r"^def jsquality\(c: Check\) -> int:\n(.*?)^\S", hook, re.S | re.M)
        assert body is not None
        code = [line for line in body.group(1).splitlines() if not line.lstrip().startswith("#")]
        self.assertEqual([], [line for line in code if "npm ci" in line])

    def test_an_unknown_argument_is_refused_with_exit_2(self) -> None:
        done = self.run_tool("--bogus", env=self.tool_env())
        self.assertEqual((2, "js-quality-report: unknown argument --bogus\n"), (done.code, done.stderr))

    def test_help_prints_the_header_without_its_comment_marks(self) -> None:
        done = self.run_tool("--help")
        lines = done.stdout.splitlines()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("Purpose: The JS/TS quality report: complexity, length, clones and coupling of the production "
                         "JS/TS", lines[0])
        self.assertIn("  scripts/js-quality-report --tools-dir         where the pinned tools live (installed or not), "
                      "and nothing else", lines)
        self.assertTrue(lines[-1].endswith("fan-out counts every module used."), lines[-1])
        self.assertEqual([], [line for line in lines if line.startswith("#")])

    def test_the_report_runs_the_librarys_report_js_over_the_checkout_into_a_scratch_directory_it_removes(self) -> None:
        self.install_tools()
        done = self.run_tool(env=self.tool_env(NODE_PATH="/elsewhere"))
        self.assertEqual(0, done.code, done.output)
        [run] = self.node_runs()
        argv = node_argv(run)
        out_dir = argv[4]
        self.assertEqual([os.path.join(LIBRARY_NODE, "report.js"), "--root", ROOT, "--out", out_dir, "--limits",
                          os.path.join(out_dir, "limits.json")], argv)
        self.assertEqual(f"report of --root {ROOT} --out {out_dir} --limits {out_dir}/limits.json\n", done.stdout)
        self.assertEqual(os.path.join(self.installed, "node_modules"), run["modules"])
        self.assertEqual(os.path.join(self.installed, "node_modules") + ":/elsewhere", run["node_path"])
        self.assertFalse(os.path.exists(out_dir), "the scratch --out is removed at the end")

    def test_out_root_and_areas_are_passed_on_in_order_and_the_out_directory_kept(self) -> None:
        self.install_tools()
        os.makedirs(self.path("checkout"))
        os.makedirs(self.path("kept"))
        done = self.run_tool("--root", "checkout", "--area", "app=app", "--out", self.path("kept"), "--areas",
                             "areas.tsv", "--area", "web:globals=web", env=self.tool_env())
        self.assertEqual(0, done.code, done.output)
        [run] = self.node_runs()
        self.assertEqual([os.path.join(LIBRARY_NODE, "report.js"), "--root", self.path("checkout"), "--out", self.path("kept"),
                          "--limits", self.path("kept", "limits.json"), "--area", "app=app", "--areas", "areas.tsv", "--area",
                          "web:globals=web"], node_argv(run))
        self.assertTrue(os.path.isfile(self.path("kept", "over-limit.tsv")))
        self.assertEqual(os.path.join(self.installed, "node_modules"), run["node_path"])

    def test_the_limits_file_holds_the_design_rules_limits_the_report_reads(self) -> None:
        self.install_tools()
        os.makedirs(self.path("kept"))
        self.assertEqual(0, self.run_tool("--out", self.path("kept"), env=self.tool_env()).code)
        limits = json.loads(self.read("kept/limits.json"))
        self.assertEqual({"cognitive": 10, "cyclomatic": 10, "innerDefs": 2, "lines": 50, "fileLines": 500}, {k: limits[k] for k in ("cognitive", "cyclomatic", "innerDefs", "lines", "fileLines")})

    def test_the_report_exits_as_report_js_does(self) -> None:
        self.install_tools()
        done = self.run_tool(env=self.tool_env(FAKE_NODE_EXIT="3"))
        self.assertEqual(3, done.code, done.output)

    def gate_root(self, baseline: str) -> str:
        """A checkout the library's gate runs in: its registry (a js row, no extra-rows command), rules, exceptions table and baseline."""
        root = self.path("gate-root")
        self.write("gate-root/ratchets.tsv", "setting\tdesign-rules\tdesign-rules.tsv\nsetting\tquality-exceptions\tquality-exceptions.tsv\n"
                   "table\tquality-exceptions.tsv\ttrailers=Complexity:cognitive\n"
                   "quality-language\tjs\tbaseline=test/resources/js-quality-baseline.tsv;areas=areas.tsv;extra-rows=true\n")
        self.write("gate-root/design-rules.tsv", "")
        self.write("gate-root/quality-exceptions.tsv", "")
        self.write("gate-root/areas.tsv", "web-js\tglobals\tweb/src/main/assets/js\n")
        self.write("gate-root/test/resources/js-quality-baseline.tsv", baseline)
        return root

    def test_check_holds_the_librarys_measure_to_the_root_s_baseline(self) -> None:
        self.install_tools()
        root = self.gate_root(LIMITS)
        clean = self.run_tool("--check", "--root", root, "--area", "ignored=x", env=self.tool_env(FAKE_OVER_LIMIT=LIMITS))
        self.assertEqual(0, clean.code, clean.output)
        [run] = self.node_runs()
        argv = node_argv(run)
        self.assertEqual([os.path.join(LIBRARY_NODE, "report.js"), "--root", root, "--out", argv[4], "--areas",
                          os.path.join(root, "areas.tsv"), "--limits", os.path.join(os.path.dirname(argv[4]), "limits.json")], argv)
        self.assertNotIn("report of", clean.stdout, "report.js's own output is not shown in a gate run")
        past = self.run_tool("--check", "--root", root, env=self.tool_env(FAKE_OVER_LIMIT=LIMITS + PAST))
        self.assertEqual(1, past.code, past.output)
        self.assertIn("web/src/main/assets/js/a.js:f", past.output)

    def test_check_passes_every_range_to_the_gate(self) -> None:
        self.install_tools()
        root = self.gate_root(LIMITS)
        self.git(root, "init", "-q")
        self.git(root, "add", "-A")
        self.git(root, "commit", "-qm", "the baseline")
        self.write("gate-root/test/resources/js-quality-baseline.tsv", LIMITS + PAST)
        self.git(root, "commit", "-qam", "a rise without its trailer")
        within = self.run_tool("--check", "--root", root, env=self.tool_env(FAKE_OVER_LIMIT=LIMITS + PAST))
        self.assertEqual(0, within.code, within.output)
        done = self.run_tool("--check", "--root", root, "--range", "HEAD~1..HEAD", "--range", "HEAD..HEAD",
                             env=self.tool_env(FAKE_OVER_LIMIT=LIMITS + PAST))
        self.assertEqual(1, done.code, done.output)
        self.assertIn("HEAD~1..HEAD: cognitive", done.output)  # an unadmitted rise, named with its range (2026-12-16)

    def test_update_rewrites_the_root_s_baseline_from_the_measure(self) -> None:
        self.install_tools()
        root = self.gate_root(LIMITS + PAST)
        done = self.run_tool("--update", "--root", root, env=self.tool_env(FAKE_OVER_LIMIT=LIMITS))
        self.assertEqual(0, done.code, done.output)
        self.assertNotIn("a.js:f", self.read("gate-root/test/resources/js-quality-baseline.tsv"))

    def test_extra_rows_measures_the_production_areas_then_reads_their_families_and_prints_no_limit(self) -> None:
        self.install_tools()
        done = self.run_tool("--extra-rows", env=self.tool_env(FAKE_OVER_LIMIT=LIMITS))
        self.assertEqual(0, done.code, done.output)
        # report.js, then the library's family_facts.js over what it measured; the same two over the Twirl templates' inline scripts
        [run, families, inline_run, inline_families] = self.node_runs()
        self.assertEqual(os.path.join(LIBRARY_NODE, "report.js"), node_argv(inline_run)[0])
        self.assertEqual(os.path.join(LIBRARY_NODE, "family_facts.js"), node_argv(inline_families)[0])
        self.assertEqual(os.path.join(LIBRARY_NODE, "report.js"), node_argv(run)[0])
        self.assertEqual(os.path.join(LIBRARY_NODE, "family_facts.js"), node_argv(families)[0])
        self.assertEqual(os.path.join(TOOLS, "ratchet-areas.tsv"), node_argv(run)[node_argv(run).index("--areas") + 1])
        self.assertEqual("", done.stdout, "no family, no inline script: no row, and a limit is the library's")


@unittest.skipUnless(js_quality_tools.ready(TOOL, tool_git.shared_runner(), os.environ),
                     "end-to-end leg not run: the tools are not installed and npm cannot install them here")
class ExtraRowsEndToEndTest(cli_harness.ToolCase):
    """What only movies measures, run for real over a fixture checkout with the pinned tools (installed in the real cache): the Twirl
    templates' inline scripts are production JS, and every family of implementations is recorded with its smells."""
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        branchy = "".join(f"    if (a > {i}) {{ if (b > {i}) {{ a += 1; }} }}\n" for i in range(1, 7))
        self.write("checkout/web/src/main/twirl/views/page.scala.html",
                   "@()\n<script>\n  function inlineBranchy(a, b) {\n" + branchy + "    return a;\n  }\n</script>\n")
        self.write("checkout/web/src/main/assets/js/plain.js", "export const x = 1;\n")

    def rows(self, *words: str) -> List[List[str]]:
        done = self.run_tool("--extra-rows", "--root", self.path("checkout"), *words)
        self.assertEqual(0, done.code, done.output)
        return [line.split("\t") for line in done.stdout.splitlines()]

    def test_a_twirl_templates_inline_script_is_measured_as_the_production_javascript_it_is(self) -> None:
        rows = self.rows()
        self.assertIn(["cognitive", "web/src/main/twirl/views/page.scala.html.script1.js:inlineBranchy", "18"], rows)
        self.assertIn(["cyclomatic", "web/src/main/twirl/views/page.scala.html.script1.js:inlineBranchy", "13"], rows)
        self.assertEqual([], [row for row in rows if row[0] == "limit"])

    def test_a_family_of_production_implementations_is_a_row_the_library_s_measure_found(self) -> None:
        self.write("checkout/infra/version-dashboard/src/source.ts", "export interface Source { fetch(): string }\n")
        for n in range(1, 6):
            self.write(f"checkout/infra/version-dashboard/src/source{n}.ts",
                       f'import {{ Source }} from "./source";\nexport class Source{n} implements Source {{ fetch(): string {{ return "{n}"; }} }}\n')
        rows = self.rows()
        self.assertIn(["family", "infra/version-dashboard/src/source.ts:Source", "0"], rows)


if __name__ == "__main__":
    unittest.main()
