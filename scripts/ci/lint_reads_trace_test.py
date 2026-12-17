#!/usr/bin/env python3
"""lint_reads_trace.py: a command's reads are seen by the access time -- every file it opens (any reader: here `cat`
and `ls`), a listed directory, a test resource through its classpath copy -- and nothing it only stats, nor a main
resource served from the classpath; a read its registry row does not select is a miss, one it selects is not; the rows
it suggests read listed directories as `<dir>/*` (one keeping a kind of file as that kind and its family), three
modules sharing a tree as `*`, five files read by name in one directory as it, a spec reading nothing as `@code`. LINT_READS_TRACE_UNDER_TEST names another copy of the tool."""

import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402
TOOL = os.environ.get("LINT_READS_TRACE_UNDER_TEST") or os.path.join(HERE, "lint_reads_trace.py")


def load_tool():
    spec = importlib.util.spec_from_file_location("lint_reads_trace", TOOL)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


T = load_tool()
# THE TRACE SEES READS BY ATIME, which a filesystem mounted noatime, or CI's Linux container's bind mount, never moves
# (2026-11-21: this test went red there). Where it does not, the cases reading atimes skip, saying so, and the tool
# itself refuses (test_a_filesystem_whose_atimes_never_move_is_refused, which runs everywhere).
FILE_READS, DIRECTORY_LISTINGS = T.atime_moves(tempfile.gettempdir())
NO_FILE_ATIMES = "file atimes do not move on this filesystem (noatime / a bind mount): the tool refuses to trace here"
NO_DIRECTORY_ATIMES = "directory atimes do not move on this filesystem: the tool refuses to trace here"

FILES = {
    ".github/workflows/a.yml": "a\n", ".github/workflows/b.yml": "b\n", "docs/notes.md": "n\n",
    "scripts/tool.sh": "echo\n", "worker/src/test/resources/fixture.txt": "f\n",
    "worker/src/main/resources/table.tsv": "t\n",
}
# a stand-in for pre-push --lint-plan: the spec is selected by a workflow or the fixture, nothing else
HOOK = """#!/bin/sh
while IFS= read -r path; do
  case "$path" in .github/workflows/*|worker/src/test/resources/fixture.txt) echo worker:deploy.ASpec ;; esac
done
"""


class LintReadsTraceTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.commit(FILES, "base")
        # sbt's copies of the resources: a test one stands for its source, a main one is the code's own reading
        for config, rel in (("test-classes", "fixture.txt"), ("classes", "table.tsv")):
            copy = os.path.join(self.repo, "worker/target/scala-3.10.1", config, rel)
            os.makedirs(os.path.dirname(copy))
            with open(copy, "w") as f:
                f.write("copy\n")
        self.cwd = os.getcwd()
        os.chdir(self.repo)

    def tearDown(self):
        os.chdir(self.cwd)

    def observed(self, script):
        files, dirs = T.tracked()
        copies = T.resource_copies(files)
        reads, run = T.observe(["sh", "-c", script], files + dirs + list(copies), copies)
        self.assertEqual(run.returncode, 0, run.stderr)
        return [p + "/" if os.path.isdir(p) else p for p in reads]

    @unittest.skipUnless(FILE_READS and DIRECTORY_LISTINGS, NO_DIRECTORY_ATIMES if FILE_READS else NO_FILE_ATIMES)
    def test_a_read_by_any_reader_is_seen_and_a_stat_is_not(self):
        reads = self.observed("cat docs/notes.md >/dev/null; ls .github/workflows >/dev/null; test -f scripts/tool.sh")
        self.assertEqual(reads, [".github/workflows/", "docs/notes.md"])

    @unittest.skipUnless(FILE_READS, NO_FILE_ATIMES)
    def test_a_test_resource_through_the_classpath_is_its_source_and_a_main_one_is_no_read(self):
        reads = self.observed("cat worker/target/scala-3.10.1/test-classes/fixture.txt "
                              "worker/target/scala-3.10.1/classes/table.tsv >/dev/null")
        self.assertEqual(reads, ["worker/src/test/resources/fixture.txt"])

    def test_a_read_stamped_by_a_clock_behind_the_traces_is_still_seen(self):
        """Linux stamps an atime from its coarse clock, a tick behind the trace's own: a read stamped before the
        command started is a read all the same."""
        script = ('python3 -c "import os, sys, time; p = sys.argv[1]; '
                  'os.utime(p, ns=(time.time_ns() - 10**9, os.stat(p).st_mtime_ns))" docs/notes.md')
        reads, run = T.observe(["sh", "-c", script], ["docs/notes.md", "scripts/tool.sh"], {})
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertEqual(reads, ["docs/notes.md"])

    def test_a_filesystem_whose_atimes_never_move_is_refused(self):
        """A trace that cannot see a read would report every row whole: it refuses, naming why, before running a spec."""
        self.assertIn("file read", T.blind((False, False)))
        self.assertIn("directory listed", T.blind((True, False)))
        self.assertIsNone(T.blind((True, True)))
        saved = T.atime_moves
        T.atime_moves = lambda root=".", host=None: (True, False)
        try:
            self.assertEqual(T.main(["worker:tools.ASpec"]), 2, "refused before any classpath or spec")
        finally:
            T.atime_moves = saved

    def test_the_probe_leaves_nothing_behind(self):
        T.atime_moves(self.repo)
        self.assertEqual(sorted(os.listdir(self.repo)), sorted({".git", "worker", ".github", "docs", "scripts"}))

    def test_unselected_names_each_file_no_selecting_row_gives_its_spec(self):
        observed = {"a": ["d/", "x", "y"], "b": ["x"]}
        self.assertEqual(["a\ty"], T.unselected(observed, {"x": {"a", "b"}, "y": {"b"}}))
        self.assertEqual(["x", "y"], T.files_read(observed))

    def test_a_read_the_row_does_not_select_is_a_miss(self):
        hook = os.path.join(self.dir.name, "hook")
        with open(hook, "w") as f:
            f.write(HOOK)
        os.chmod(hook, 0o755)
        observed = {"worker:deploy.ASpec": [".github/workflows/", ".github/workflows/a.yml", "docs/notes.md"]}
        self.assertEqual(T.misses(observed, hook), ["worker:deploy.ASpec\tdocs/notes.md"])

    @unittest.skipUnless(FILE_READS and DIRECTORY_LISTINGS, NO_DIRECTORY_ATIMES if FILE_READS else NO_FILE_ATIMES)
    def test_a_walk_lists_a_directory_holding_only_directories(self):
        self.assertEqual(self.observed("find .github >/dev/null"), [".github/", ".github/workflows/"])

    def test_the_suggested_row_reads_listed_directories_and_shared_trees_as_globs(self):
        files = [".github/workflows/a.yml", ".github/workflows/b.yml", "docs/notes.md", "web/src/main/twirl/x.html"] \
            + [f"{m}/src/{c}/scala/X.scala" for m in ("base", "common", "web") for c in ("main", "test", "it")]
        observed = {
            "worker:deploy.ASpec": [".github/workflows/", ".github/workflows/a.yml", ".github/workflows/b.yml",
                                    "docs/notes.md"],
            # a walk of every tree's scala/, three modules: their modules and configs read as `*`
            "common:tools.BSpec": [f"{m}/src/{c}/scala/" for m in ("base", "common", "web") for c in ("main", "test", "it")]
                                  + ["web/src/main/twirl/"],
            # three modules' test trees: the module read as `*`, the config kept (no production change selects it)
            "common:tools.CSpec": [f"{m}/src/test/scala/" for m in ("base", "common", "web")],
            "web:tools.DSpec": [],
        }
        self.assertEqual(T.suggest(observed, files), {
            "worker:deploy.ASpec": [".github/workflows/*", "docs/notes.md"],
            "common:tools.BSpec": ["*/src/*/scala/*", "web/src/main/twirl/*"],
            "common:tools.CSpec": ["*/src/test/scala/*"],
            "web:tools.DSpec": ["@code"],
        })

    def test_a_walk_keeping_one_kind_of_file_is_read_as_that_kind_and_its_family(self):
        files = ["worker/src/main/scala/A.scala", "worker/src/main/resources/t.tsv", ".github/workflows/a.yml",
                 ".github/workflows/README.md"]
        observed = {"worker:tools.ASpec": ["worker/src/main/", "worker/src/main/scala/", "worker/src/main/resources/",
                                           "worker/src/main/scala/A.scala"],
                    "worker:deploy.BSpec": [".github/workflows/", ".github/workflows/a.yml"]}
        self.assertEqual(T.suggest(observed, files), {
            "worker:tools.ASpec": ["worker/src/main/*.java", "worker/src/main/*.scala"],
            "worker:deploy.BSpec": [".github/workflows/*.yaml", ".github/workflows/*.yml"],
        })

    def test_files_read_by_name_in_one_directory_are_read_as_it(self):
        pages = [f"test/resources/fixtures/kinoteka/film/{n}" for n in range(6)]
        self.assertEqual(T.suggest({"scrapers:clients.ASpec": pages + ["data/x.json"]}, pages),
                         {"scrapers:clients.ASpec": ["data/x.json", "test/resources/fixtures/kinoteka/film/*"]})


class PureReadingsTest(unittest.TestCase):
    def test_classpath_lines_take_the_tabbed_lines(self):
        self.assertEqual(T.classpath_lines(["web\t/a:/b\n", "no tab\n", "worker\t/c\n"]), {"web": "/a:/b", "worker": "/c"})

    def test_an_export_gives_one_classpath_each_in_order_or_none(self):
        out = "[info] x\n\x1b[0J/a/b:/c\n/d:/e\n"
        self.assertEqual(T.exported_classpaths(["web", "worker"], 0, out), {"web": "/a/b:/c", "worker": "/d:/e"})
        self.assertIsNone(T.exported_classpaths(["web", "worker", "common"], 0, out))
        self.assertIsNone(T.exported_classpaths(["web", "worker"], 1, out))

    def test_directories_are_marked_with_a_slash_and_paths_sorted(self):
        self.assertEqual(T.marked_directories({"b": False, "a": True}), ["a/", "b"])

    def test_observed_lists_every_read_then_the_specs_reading_nothing(self):
        self.assertEqual(T.observed_text({"s": ["a", "b"], "t": [], "u": ["c"]}), "s\ta\ns\tb\nu\tc\nt\t\n")


class TableHost:
    """lint_reads_trace.Host over tables: the tracked files, the directories, which paths a command reads, what runs print."""

    def __init__(self, files=(), directories=(), reads=(), lines=None, returncode=0, stdout="", exported=None):
        self.files = set(files)
        self.directories = set(directories)
        self.reads = set(reads)
        self.lines = lines or {}
        self.returncode = returncode
        self.stdout = stdout
        self.exported = exported
        self.aged = []
        self.written = {}
        self.ran = []

    def git_files(self):
        return "\0".join(sorted(self.files | {"gone"})) + "\0"

    def is_file(self, path):
        return path in self.files

    def is_directory(self, path):
        return path in self.directories

    def list_directory(self, directory):
        return sorted({p[len(directory) + 1:].split("/")[0] for p in self.files | self.directories if p.startswith(directory + "/")})

    def age(self, path):
        self.aged.append(path)

    def moved(self, path):
        return path in self.reads

    def run(self, command, cwd):
        self.ran.append((command, cwd))
        return subprocess.CompletedProcess(command, self.returncode, self.stdout, "")

    def probe_atimes(self, root):
        return (True, True)

    def read_lines(self, path):
        return self.lines[path]

    def write_text(self, path, text):
        self.written[path] = text

    def sbt_export(self, modules):
        return subprocess.CompletedProcess([], 0 if self.exported else 1, "\n".join(self.exported or []), "")


class TraceDecisionsTest(unittest.TestCase):
    def test_tracked_files_are_those_git_lists_that_exist_and_every_directory_above_them(self):
        host = TableHost(files=["a/b/c.txt", "d.txt"])
        self.assertEqual((["a/b/c.txt", "d.txt"], ["a", "a/b"]), T.tracked(host))

    def test_a_resource_copy_stands_for_its_tracked_resource_where_sbt_made_it(self):
        host = TableHost(files=["worker/target/scala-3/test-classes/f.txt", "worker/target/scala-3/classes/t.tsv"])
        copies = T.resource_copies(["worker/src/test/resources/f.txt", "worker/src/main/resources/t.tsv",
                                    "worker/src/it/resources/x.txt"], host)
        self.assertEqual({"worker/target/scala-3/test-classes/f.txt": "worker/src/test/resources/f.txt",
                          "worker/target/scala-3/classes/t.tsv": "worker/src/main/resources/t.tsv"}, copies)

    def test_what_a_command_opened_is_what_moved_less_class_files_and_main_resources(self):
        host = TableHost(reads={"a.txt", "w/target/scala-3/test-classes/f.txt", "A.class", "w/target/scala-3/classes/t.tsv"})
        watched = ["a.txt", "b.txt", "A.class", "w/target/scala-3/test-classes/f.txt", "w/target/scala-3/classes/t.tsv"]
        reads, run = T.observe(["cmd"], watched, {"w/target/scala-3/test-classes/f.txt": "w/src/test/resources/f.txt"}, "web", host)
        self.assertEqual(["a.txt", "w/src/test/resources/f.txt"], reads)
        self.assertEqual(watched, host.aged)
        self.assertEqual([(["cmd"], "web")], host.ran)

    def test_a_spec_is_traced_twice_and_keeps_what_both_runs_opened_a_directory_with_a_slash(self):
        host = TableHost(reads={"a.txt", "d"}, directories={"d"}, stdout="Suites: completed 1")
        reads, green_both = T._trace_spec("worker:x.ASpec", "cp", ["a.txt", "d", "b.txt"], {}, host)
        self.assertEqual((["a.txt", "d/"], True), (reads, green_both))
        self.assertEqual(2, len(host.ran))
        self.assertFalse(T._trace_spec("worker:x.ASpec", "cp", ["a.txt"], {}, TableHost(returncode=1))[1])

    def test_classpaths_come_from_the_given_file_and_one_export_for_the_rest(self):
        host = TableHost(lines={"given.tsv": ["a\t/cp-a\n"]}, exported=["/cp-b:/x"])
        self.assertEqual({"a": "/cp-a", "b": "/cp-b:/x"}, T.classpaths(["a", "b"], "given.tsv", host))
        with self.assertRaises(SystemExit):
            T.classpaths(["b"], None, TableHost())

    def test_the_registry_specs_leave_out_the_rows_that_select_nothing(self):
        host = TableHost(lines={T.REGISTRY: ["# c\n", "a:X\t@code\n", "b:Y\t-\n", "\n"]})
        self.assertEqual(["a:X"], T.registry_specs(host))

    def test_a_kept_trace_reads_back_with_its_silent_specs(self):
        host = TableHost(lines={"t.tsv": ["s1\ta\n", "s1\tb/\n", "s2\t\n"]})
        self.assertEqual({"s1": ["a", "b/"], "s2": []}, dict(T.read_observed("t.tsv", host)))

    def test_a_blind_filesystem_is_refused_before_any_spec_runs(self):
        class Blind(TableHost):
            def probe_atimes(self, root):
                return (True, False)
        self.assertEqual(2, T.main(["worker:x.ASpec"], Blind()))

if __name__ == "__main__":
    unittest.main()
