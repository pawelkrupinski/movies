#!/usr/bin/env python3
"""scripts/title-trace, black-box: the raw title handed to ONE JVM whole, each ref laid out once with the tracer's files
dropped in, two refs' traces printed and diffed to the steps that moved, a batch diffed to the billings that moved, a call
naming no country refused. java and sbt are fakes; the repository is a scratch one holding a copy of the tool and the
scripts it runs. Ported from title-trace-test.sh case for case; the same cases hold the shell tool and its Python rewrite
(the extensionless name, whichever it execs); the scratch repository is identity_tool_fixture.py's."""
from __future__ import annotations

import glob
import os
import unittest
from typing import List

from identity_tool_fixture import cli_harness, tool_repo

RAW = "Pokaz przyjazny osobom z ADHD: Kandydaci śmierci"
TRACED = ("worker/src/test/scala/services/identity/TitleTrace.scala", "worker/src/fixtures/scala/tools/SearchQueryMarkers.scala",
          "worker/src/fixtures/scala/tools/CinemaSlotInvariants.scala")
# java prints a trace whose search step is the tree's build.sbt: the code a ref holds; a batch two billings, the second's
# search step the tree's build.sbt. Each call's directory noted beside the harness's argv log.
JAVA = '''pwd >> "$WORK/dirs"
case " $* " in *" --batch "*)
  printf '### pl\\tKino Muza\\tAmator\\n3. search: same\\n'
  printf '### pl\\tKino Muza\\tObsession (18)\\n3. search: %s\\n' "$(cat build.sbt)"; exit 0 ;;
esac
echo "1. ingest"
echo "3. search: $(cat build.sbt)"'''


class TitleTraceTest(cli_harness.ToolCase):
    TOOL = ""

    def setUp(self) -> None:
        super().setUp()
        repo = tool_repo(self, ("title-trace", "title_trace.py", "title-trace-tool-files.txt", "identity-tools", "identity_tools_cli.py",
                                "tool-conventions", "tool_conventions_cli.py", "jvm-gate", "jvm_gate_cli.py", "gate_run.py", "gov_run.py"), TRACED, "rule a\n", "rule b\n")
        self.checkout, self.base = repo.checkout, repo.base
        self.fakes.script("java", JAVA)

    def trace(self, *args: str) -> cli_harness.Done:
        return self.run_tool(*args, tool=os.path.join(self.checkout, "scripts", "title-trace"),
                             env={"KINOWO_IDENTITY_CACHE": self.path("cache"), "WORK": self.work})

    def java_calls(self) -> List[List[str]]:
        return self.fakes.calls("java")

    def traced(self, *argv: str) -> int:
        """The java calls running TitleTrace with exactly these arguments after the class."""
        def after(call: List[str]) -> List[str]:
            return call[call.index("services.identity.TitleTrace") + 1:] if "services.identity.TitleTrace" in call else []
        return sum(1 for call in self.java_calls() if after(call) == list(argv))

    def refs(self) -> List[str]:
        return [d for d in glob.glob(self.path("cache", "refs", "*")) if os.path.isdir(d)]

    def test_without_a_ref_this_checkouts_code_traces_the_title_whole(self) -> None:
        done = self.trace(RAW, "--country", "pl", "--venue", "Kino Muza")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, self.traced(RAW, "--country", "pl", "--venue", "Kino Muza"), self.java_calls())
        self.assertEqual(os.path.realpath(self.checkout), os.path.realpath(self.read("dirs").strip()))
        self.assertIn("3. search: rule b\n", done.stdout)

    def test_two_refs_each_laid_out_once_traced_in_its_own_jvm_and_diffed(self) -> None:
        done = self.trace("Obsession (18)", "--country", "uk", "--ref", "HEAD~1", "--ref", "HEAD")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(2, len(self.refs()), "each ref is laid out once in the cache")
        with open(self.path("cache", "refs", self.base, TRACED[0])) as f:
            self.assertEqual(f"// {TRACED[0]}\n", f.read(), "...with the tracer dropped in")
        self.assertEqual(2, self.traced("Obsession (18)", "--country", "uk"))
        moved = [line for line in done.stdout.splitlines() if line.startswith(("-3.", "+3."))]
        self.assertEqual(["-3. search: rule a", "+3. search: rule b"], moved)

    def test_two_refs_of_one_code_say_so(self) -> None:
        done = self.trace("Obsession (18)", "--country", "uk", "--ref", "HEAD", "--ref", "HEAD")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, done.stdout.count("every step the same"))

    def test_a_batch_one_jvm_a_ref_names_only_the_billing_that_moved_and_counts_it(self) -> None:
        batch = self.write("batch.tsv", "pl\tKino Muza\tAmator\npl\tKino Muza\tObsession (18)\n")
        done = self.trace("--batch", batch, "--ref", "HEAD~1", "--ref", "HEAD")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(2, self.traced("--batch", batch))
        moved = [line for line in done.stdout.splitlines() if line.startswith(("###", "-3", "+3"))]
        self.assertEqual(["### pl\tKino Muza\tObsession (18)", "-3. search: rule a", "+3. search: rule b"], moved)
        self.assertEqual(1, done.stdout.count("1 of 2 billings moved"))

    def test_compiles_lays_a_ref_out_with_the_tracer_and_compiles_it_tracing_nothing(self) -> None:
        done = self.trace("--compiles", "HEAD~1")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, len(glob.glob(self.path("cache", "refs", "*", TRACED[0]))))
        self.assertEqual([], self.java_calls())

    def test_usage_errors(self) -> None:
        self.assertEqual(2, self.trace("Obsession (18)").code, "a call naming no country")
        self.assertEqual(2, self.trace("Obsession", "Lalka", "--country", "pl").code, "two raw titles")
        self.assertEqual(2, self.trace("Obsession", "--country").code, "a flag given last, with no value")
        missing = self.path("nope", "batch.tsv")
        done = self.trace("--batch", missing)
        self.assertEqual(2, done.code, "a --batch in a directory that is not there, never read from / instead")
        self.assertIn(f"no directory {self.path('nope')}", done.stderr)


class MovedKeysTest(unittest.TestCase):
    def test_a_billing_moves_when_its_trace_differs_or_only_the_second_ref_has_it(self) -> None:
        import title_trace
        first = {"a": ["1"], "b": ["2"], "gone": ["3"]}
        second = {"a": ["1"], "b": ["2 changed"], "new": ["4"]}
        self.assertEqual(["b", "gone", "new"], title_trace.moved_keys(first, second))


class InMemoryFilesTest(unittest.TestCase):
    """What the tool reads from the disk, through an in-memory Files."""

    def test_a_batchs_traces_are_read_with_undecodable_bytes_replaced(self) -> None:
        import title_trace
        from seams.tool_files import Files
        files = Files.in_memory()
        files.write_bytes("/work/0.txt", b"### a\nfirst \xff\n### b\nsecond\n")
        self.assertEqual({"a": ["first \ufffd\n"], "b": ["second\n"]}, title_trace.traces(files, "/work/0.txt"))

    def test_a_batch_names_a_file_that_is_there_and_a_directory_that_is(self) -> None:
        import title_trace
        from cli import tool_cli
        from seams.tool_files import Files
        files = Files.in_memory()
        files.write_text("/work/in/batch.txt", "x")
        options = title_trace.Options(files, batch="/work/in/batch.txt")
        self.assertEqual(["--batch", "/work/in/batch.txt"], options.trace_args())
        with self.assertRaises(tool_cli.Refused):
            title_trace.Options(files, batch="/work/in/other.txt").trace_args()
        with self.assertRaises(tool_cli.UsageError) as refused:
            title_trace.absolute_path(files, "--batch", "/work/nope/batch.txt")
        self.assertIn("no directory /work/nope", str(refused.exception))


if __name__ == "__main__":
    unittest.main()
