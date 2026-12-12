#!/usr/bin/env python3
"""spec_reads_guard.py: a push changing a registered spec's source traces that spec alone (none when no registered spec
changed, a `-` row never); a fixture spec opening a path its row does not select fails, naming the path and the row to fix,
one opening only what its row selects passes. The trace is lint_reads_trace's own miss logic (T.misses) over a fixture's
observed reads and a stand-in for `pre-push --lint-plan`; the real run of a spec (sbt, atimes) is lint_reads_trace_test.py's.
Run: python3 scripts/ci/spec_reads_guard_test.py"""
import contextlib
import io
import os
import sys
import tempfile
import unittest
from typing import Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
os.environ.setdefault("KINOWO_GOVERNOR", "0")
import lint_reads_trace as T  # noqa: E402
import spec_reads_guard as G  # noqa: E402

SPEC = "worker:deploy.FixtureSpec"
SOURCE = "worker/src/test/scala/deploy/FixtureSpec.scala"
# a stand-in for pre-push --lint-plan: the row of the fixture spec selects a workflow and one fixture, nothing else
HOOK = """#!/bin/sh
while IFS= read -r path; do
  case "$path" in .github/workflows/a.yml|worker/src/test/resources/listed.txt) echo worker:deploy.FixtureSpec ;; esac
done
"""


class FakeTrace:
    """lint_reads_trace's registry and miss logic, the spec's run replaced by the reads a fixture says it opened."""
    def __init__(self, hook: str, reads: Dict[str, List[str]], registered: List[str]):
        self.hook, self.reads, self.registered, self.traced = hook, reads, registered, []

    def registry_specs(self) -> List[str]:
        return self.registered

    def main(self, specs: List[str]) -> int:
        self.traced = specs
        found = T.misses({s: self.reads[s] for s in specs}, self.hook)
        for line in found:
            print(line)
        return 1 if found else 0


class SpecReadsGuardTest(unittest.TestCase):
    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.hook = os.path.join(self.dir.name, "hook")
        with open(self.hook, "w") as f:
            f.write(HOOK)
        os.chmod(self.hook, 0o755)

    def run_guard(self, reads: List[str], paths: List[str], registered: List[str] = [SPEC]):
        trace = FakeTrace(self.hook, {SPEC: reads}, registered)
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            code = G.guard(paths, trace)
        return code, err.getvalue(), trace

    def test_a_spec_opening_a_path_its_row_does_not_select_fails_naming_the_path_and_the_row(self):
        code, said, _ = self.run_guard([".github/workflows/a.yml", "docs/notes.md"], [SOURCE])
        self.assertEqual(code, 1)
        self.assertIn("worker:deploy.FixtureSpec opens docs/notes.md", said)
        self.assertIn("scripts/hooks/lint-registry.tsv", said)

    def test_a_spec_opening_only_what_its_row_selects_passes(self):
        code, said, trace = self.run_guard([".github/workflows/a.yml", "worker/src/test/resources/listed.txt"], [SOURCE])
        self.assertEqual((code, trace.traced), (0, [SPEC]))
        self.assertIn("every read selected", said)

    def test_what_the_environment_opens_is_no_spec_read(self):
        code, _, _ = self.run_guard([".github/workflows/a.yml", "scripts/sbt-warm"], [SOURCE])
        self.assertEqual(code, 0)

    def test_no_registered_spec_changed_traces_nothing(self):
        code, _, trace = self.run_guard(["docs/notes.md"], ["scripts/tool.py", "worker/src/main/scala/A.scala", SOURCE],
                                        registered=[])
        self.assertEqual((code, trace.traced), (0, []))

    def test_changed_specs_are_the_registered_ones_whose_own_source_changed(self):
        paths = [SOURCE, "web/src/test/scala/a/b/OtherSpec.scala", "worker/src/test/scala/deploy/Helper.scala",
                 "worker/src/main/scala/deploy/FixtureSpec.scala"]
        registered = {SPEC, "web:a.b.OtherSpec", "worker:deploy.OffSpec"}
        self.assertEqual(G.changed_specs(paths, registered), ["web:a.b.OtherSpec", SPEC])
        self.assertEqual(G.changed_specs(paths, {SPEC}), [SPEC])
        self.assertEqual(G.changed_specs(paths, set()), [])

    def test_the_selection_is_the_hooks_own_plan_for_a_push_of_the_path_alone(self):
        os.chdir(os.path.dirname(os.path.dirname(HERE)))  # the registry is read from the root
        fixture = "test/resources/fixtures/cineamo/api.cineamo.com/showings.328733c7"
        got = G.in_process_selections([fixture, "docs/notes.md"])
        self.assertIn("scrapers:clients.cineamo.CineamoClientSpec", got[fixture])
        self.assertNotIn("scrapers:clients.cineamo.CineamoClientSpec", got["docs/notes.md"])


if __name__ == "__main__":
    unittest.main()
