#!/usr/bin/env python3
"""spec_reads_guard.py: a push changing a registered spec's source traces that spec alone (none when no registered spec
changed, a `-` row never); a fixture spec opening a path its row does not select fails, naming the path and the row to fix,
one opening only what its row selects passes. The trace is lint_reads_trace's own miss logic (T.misses) over a fixture's
observed reads and a stand-in for `pre-push --lint-plan`; the real run of a spec (sbt, atimes) is lint_reads_trace_test.py's.
Run: python3 scripts/ci/spec_reads_guard_test.py"""
import os
import sys
import subprocess
import tempfile
import threading
import unittest
import unittest.mock
from typing import Dict, List, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
os.environ.setdefault("KINOWO_GOVERNOR", "0")
import lint_reads_trace as T  # noqa: E402
import spec_reads_guard as G  # noqa: E402
import spec_reads_isolation as isolation  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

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
        self.hook, self.reads, self.registered, self.traced, self.exported = hook, reads, registered, [], []

    def registry_specs(self) -> List[str]:
        return self.registered

    def classpaths(self, modules: List[str], given: Optional[str]) -> Dict[str, str]:
        self.exported.append(modules)
        return {m: f"/repo/{m}/target/classes:/jars/{m}.jar" for m in modules}

    def main(self, args: List[str]) -> int:
        self.traced = args
        specs = args[2:] if args[:1] == ["--classpaths"] else args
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
        said: List[str] = []
        code = G.guard(paths, trace, lambda specs: G.traced(trace, specs), lambda: 0.0, said.append)
        return code, "".join(said), trace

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
        with open(os.path.join(os.path.dirname(os.path.dirname(HERE)), G.REGISTRY)) as f:
            registry = f.read()
        fixture = "test/resources/fixtures/cineamo/api.cineamo.com/showings.328733c7"
        got = G.in_process_selections(registry, [fixture, "docs/notes.md"])
        self.assertIn("scrapers:clients.cineamo.CineamoClientSpec", got[fixture])
        self.assertNotIn("scrapers:clients.cineamo.CineamoClientSpec", got["docs/notes.md"])


class FakeClone:
    """isolation.TreeClone over a recorded script: what it was asked, in order."""
    def __init__(self, failed: str = "", can: bool = True):
        self.failed, self.calls, self.can = failed, [], can

    def available(self) -> bool:
        return self.can

    def tracked(self, root: str) -> List[str]:
        return ["worker/src/test/resources/a.txt", "worker/src/main/resources/m.txt", "docs/x.md"]

    def scratch(self, root: str) -> str:
        return "/scratch"

    def copy(self, root: str, dest: str, files: List[str]) -> str:
        self.calls.append(("copy", dest))
        return self.failed

    def enter(self, path: str) -> str:
        self.calls.append(("enter", path))
        return "/repo"

    def remove(self, path: str) -> None:
        self.calls.append(("remove", path))


class CloneTest(unittest.TestCase):
    def test_a_clone_serves_the_test_resources_ahead_of_the_classpath_and_never_the_main_ones(self):
        self.assertEqual(G.test_resource_dirs(["worker/src/test/resources/a.txt", "worker/src/main/resources/m.txt",
                                               "web/src/page/resources/b/c.js", "x/y.md"]),
                         ["web/src/page/resources", "worker/src/test/resources"])
        text = G.classpath_text({"worker": "/cp", "web": "/web-cp"}, "/s", ["web/src/page/resources", "worker/src/test/resources"])
        self.assertEqual(text, "worker\t/s/worker/src/test/resources:/cp\nweb\t/s/web/src/page/resources:/web-cp\n")

    def run_in_clone(self, clone: FakeClone, trace: FakeTrace):
        files = Files.in_memory("/work")
        files.make_directories("/scratch")
        return G.trace_in_clone(trace, [SPEC], "/repo", clone, files, "/cache"), files

    def test_the_spec_is_traced_inside_the_clone_which_is_left_and_removed_after(self):
        clone, trace = FakeClone(), FakeTrace("", {SPEC: []}, [SPEC])
        (code, misses), files = self.run_in_clone(clone, trace)
        self.assertEqual((code, misses, trace.traced), (0, [], ["--classpaths", "/scratch/classpaths.tsv", SPEC]))
        self.assertEqual(clone.calls, [("copy", "/scratch"), ("enter", "/scratch"), ("enter", "/repo"), ("remove", "/scratch")])
        self.assertIn("/scratch/worker/src/test/resources:", files.read_text("/scratch/classpaths.tsv"))

    def test_a_clone_that_cannot_be_made_traces_nothing_and_is_removed(self):
        clone, trace = FakeClone("no clone"), FakeTrace("", {SPEC: []}, [SPEC])
        (code, misses), _ = self.run_in_clone(clone, trace)
        self.assertEqual((code, misses, trace.traced), (2, [], []))
        self.assertEqual(clone.calls[-1], ("remove", "/scratch"))


class ClasspathCacheTest(unittest.TestCase):
    """The Test classpaths kept per build, so no landing asks the warm sbt server (4-21 s) for what the last one knew."""
    def setUp(self) -> None:
        self.files = Files.in_memory("/work")
        for path in ("/repo/worker/target/classes", "/jars/worker.jar", "/other/worker/target/classes"):
            self.files.make_directories(path)
        self.trace = FakeTrace("", {}, [])

    def classpaths(self, root: str = "/repo", key: str = "k1") -> Dict[str, str]:
        return G.cached_classpaths(self.trace, ["worker"], root, key, self.files, "/cache")

    def test_a_kept_classpath_is_not_asked_of_sbt_again(self):
        first = self.classpaths()
        self.assertEqual((self.classpaths(), self.trace.exported), (first, [["worker"]]))

    def test_another_build_asks_again(self):
        self.classpaths()
        self.classpaths(key="k2")
        self.assertEqual(self.trace.exported, [["worker"], ["worker"]])

    def test_another_checkout_of_the_same_build_gets_its_own_paths_from_the_kept_one(self):
        self.classpaths()
        self.assertEqual(self.classpaths(root="/other"), {"worker": "/other/worker/target/classes:/jars/worker.jar"})
        self.assertEqual(self.trace.exported, [["worker"]])

    def test_a_kept_classpath_naming_a_path_that_is_gone_is_asked_again(self):
        self.classpaths()
        self.files.disk.remove_tree("/jars/worker.jar")
        self.classpaths()
        self.assertEqual(len(self.trace.exported), 2)

    def test_the_key_is_the_digest_of_the_build_definition_files_alone(self):
        files = Files.in_memory("/work")
        for path, text in (("/r/build.sbt", "a"), ("/r/project/Dep.scala", "b"), ("/r/docs/x.md", "c")):
            files.write_text(path, text)
        tracked = ["build.sbt", "project/Dep.scala", "docs/x.md"]
        key = G.build_key(tracked, "/r", files)
        files.write_text("/r/docs/x.md", "changed")
        self.assertEqual(G.build_key(tracked, "/r", files), key)
        files.write_text("/r/project/Dep.scala", "changed")
        self.assertNotEqual(G.build_key(tracked, "/r", files), key)


class NoCloneTest(unittest.TestCase):
    def test_a_platform_that_cannot_clone_skips_said_and_never_refuses(self):
        """ci-runner is Linux: the hook treats any non-zero exit as a failure, so no-clone must be exit 0 and a SKIPPED line."""
        clone, trace = FakeClone(can=False), FakeTrace("", {SPEC: ["docs/unlisted.md"]}, [SPEC])
        said: List[str] = []
        files = Files.in_memory("/work")
        code = G.guard([SOURCE], trace, lambda specs: G.trace_in_clone(trace, specs, "/repo", clone, files, "/cache"),
                       lambda: 0.0, said.append)
        self.assertEqual((code, clone.calls, trace.traced), (0, [], []))
        self.assertIn("SKIPPED 1 spec(s)", "".join(said))


class RealCloneTest(ScratchRepositoryCase):
    def test_a_system_without_clonefile_cannot_clone_and_says_so(self):
        """Linux has no clonefile: the clone is refused (the guard says it could not trace), never a crash."""
        self.commit({"a.txt": "a\n"}, "base")
        with unittest.mock.patch("ctypes.CDLL", return_value=object()):
            said = isolation.TreeClone().copy(self.repo, os.path.join(self.dir.name, "clone"), ["a.txt"])
        self.assertIn("could not clone a.txt", said)

    def test_the_files_are_cloned_side_by_side_and_all_of_them(self):
        """25,600 clones one at a time are 6-10 s of kernel work: slices of them run on a few threads."""
        self.commit({f"d{i % 5}/f{i}.txt": f"{i}\n" for i in range(40)}, "base")
        threads = set()

        class Recording(isolation.TreeClone):
            def clone_file(self, source: str, target: str) -> bool:
                threads.add(threading.get_ident())
                return super().clone_file(source, target)

        dest = os.path.join(self.dir.name, "clone")
        os.environ["AGENTCTL_GOV_WIDTH"] = "4"
        self.addCleanup(os.environ.pop, "AGENTCTL_GOV_WIDTH", None)
        clone = Recording()
        if clone.copy(self.repo, dest, clone.tracked(self.repo)):
            self.skipTest("this filesystem cannot clone files")
        self.assertGreater(len(threads), 1)
        self.assertTrue(all(os.path.isfile(os.path.join(dest, f"d{i % 5}/f{i}.txt")) for i in range(40)))

    def test_a_read_of_the_checkout_never_moves_the_clones_access_time(self):
        """The point of the clone: a concurrent step reading the checkout leaves the clone's atimes alone."""
        self.commit({"a.txt": "a\n"}, "base")
        dest = os.path.join(self.dir.name, "clone")
        clone = isolation.TreeClone()
        if clone.copy(self.repo, dest, clone.tracked(self.repo)):
            self.skipTest("this filesystem cannot clone files")
        old = 946684800 * 10**9
        for p in (os.path.join(self.repo, "a.txt"), os.path.join(dest, "a.txt")):
            os.utime(p, ns=(old, os.stat(p).st_mtime_ns))
        subprocess.run(["cat", os.path.join(self.repo, "a.txt")], stdout=subprocess.DEVNULL, check=True)
        self.assertEqual(os.stat(os.path.join(dest, "a.txt")).st_atime_ns, old)


if __name__ == "__main__":
    unittest.main()
