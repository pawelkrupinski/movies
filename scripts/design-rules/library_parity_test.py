#!/usr/bin/env python3
# script-test-reads: scripts/lib/* scripts/ci/* scripts/design-rules/* vendor/ratchets/python/*
"""THE PARITY CONTRACT (library_parity.py): `before` runs the release HEAD pins, `after` the vendored tree as it is, each side in an
environment of its own; the verdict is every judge's lines and the worst exit code; a call off the contract's shape is exit 2."""
from __future__ import annotations

import io
import os
import re
import sys
import tarfile
import unittest
from contextlib import redirect_stdout, redirect_stderr
from typing import List, Optional, cast

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import library_parity  # noqa: E402
import ratchets_path  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams import tool_files  # noqa: E402
from seams.in_memory_disk import InMemoryDisk  # noqa: E402


def archive(name: str, body: bytes, *more: tuple) -> bytes:
    out = io.BytesIO()
    with tarfile.open(fileobj=out, mode="w") as tar:
        for member, content in ((name, body), *more):
            info = tarfile.TarInfo(member)
            info.size = len(content)
            tar.addfile(info, io.BytesIO(content))
    return out.getvalue()


class Judges(tool_process.RecordingRunner):
    """HEAD is `abc`, its vendored python holds one module, and each judge answers by its script's name."""

    def __init__(self, shell_code: int = 0, nosync_code: int = 0) -> None:
        super().__init__()
        self.codes = {"shell_gate.py": shell_code, "nosync-report": nosync_code, "py_quality_report.py": 0}

    def captured(self, command: tool_process.Command) -> tool_process.Captured:
        argv = list(command.argv)
        if argv[0] == "git" and argv[1] == "rev-parse":
            return tool_process.Captured(0, "abc\n", "")
        if argv[0] == "git" and argv[1] == "archive":
            data = archive("vendor/ratchets/python/ratchets/a.py", b"x = 1\n", ("vendor/ratchets/defaults/d.tsv", b"d\n"),
                           ("vendor/ratchets/node/js-quality/package.json", b"{}\n"))
            return tool_process.Captured(0, "", "", raw_stdout=data)
        for script, code in self.codes.items():
            if any(os.path.basename(word) == script for word in argv):
                return tool_process.Captured(code, f"{script} said\n", "")
        return tool_process.Captured(0, "", "")

    def judges(self) -> List[tool_process.Command]:
        return [c for c in self.commands if any(os.path.basename(w) in self.codes for w in c.argv)]


def verdict(side: str, runner: Judges, files: tool_files.Files) -> "tuple[int, str]":
    out = io.StringIO()
    with redirect_stdout(out), redirect_stderr(io.StringIO()):
        code = library_parity.verdict(side, "A..B", runner, {"HOME": "/h", ratchets_path.OVERRIDE: "/stale"}, files)
    return code, out.getvalue()


class WholeWritesOnly(InMemoryDisk):
    """A disk that refuses a write in place (one `replace` does not make): the parity workflow judges ranges concurrently
    (`--jobs`), and another `before` call could import a pinned module this one has half written."""

    def __init__(self) -> None:
        super().__init__()
        self.replacing = False

    def replace(self, path: str, data: bytes, mode: Optional[int]) -> None:
        self.replacing = True
        try:
            super().replace(path, data, mode)
        finally:
            self.replacing = False

    def write(self, path: str, data: bytes) -> None:
        if not self.replacing:
            raise AssertionError(f"{path}: written in place, not replaced whole")
        super().write(path, data)


class LibraryParityTest(unittest.TestCase):
    def test_before_runs_the_pinned_release_and_after_the_vendored_tree(self) -> None:
        runner, files = Judges(), tool_files.Files.in_memory("/work")
        verdict("before", runner, files)
        verdict("after", runner, files)
        each = len(runner.judges()) // 2  # one run of the judges per side
        before, after = runner.judges()[:each], runner.judges()[each:]
        self.assertTrue(all(c.env[ratchets_path.OVERRIDE].endswith("/target/library-parity/abc") for c in before))
        self.assertTrue(all(ratchets_path.OVERRIDE not in c.env for c in after))  # a stale override never reaches the vendored side
        self.assertTrue(files.is_file(os.path.join(library_parity.ROOT, "target/library-parity/abc/ratchets/a.py")))

    def test_the_pinned_defaults_are_exported_where_the_library_looks_for_them(self) -> None:
        runner, files = Judges(), tool_files.Files.in_memory("/work")
        verdict("before", runner, files)
        self.assertTrue(files.is_file(os.path.join(library_parity.ROOT, "target/library-parity/defaults/d.tsv")))

    def test_the_pinned_js_quality_package_is_exported_where_the_library_looks_for_it(self) -> None:
        runner, files = Judges(), tool_files.Files.in_memory("/work")
        verdict("before", runner, files)
        self.assertTrue(files.is_file(os.path.join(library_parity.ROOT, "target/library-parity/node/js-quality/package.json")))

    def test_the_pinned_release_is_exported_whole_file_by_file_for_concurrent_calls(self) -> None:
        files = tool_files.Files(WholeWritesOnly(), "/work")
        self.assertEqual(0, verdict("before", Judges(), files)[0])
        self.assertTrue(files.is_file(os.path.join(library_parity.ROOT, "target/library-parity/abc/ratchets/a.py")))

    def test_every_judge_runs_over_the_range_and_the_worst_exit_code_wins(self) -> None:
        code, said = verdict("after", Judges(shell_code=1, nosync_code=2), tool_files.Files.in_memory("/work"))
        self.assertEqual(2, code)
        self.assertIn("shell_gate.py said", said)
        self.assertIn("nosync-report said", said)

    def test_a_judge_that_holds_leaves_exit_zero(self) -> None:
        self.assertEqual(0, verdict("after", Judges(), tool_files.Files.in_memory("/work"))[0])

    def test_an_update_says_only_what_a_refusing_gate_refused_never_the_tools_setup(self) -> None:
        """The first update of a run installs the pinned pyright and builds the numpy venv and says so, on one side alone;
        `parity updates --expected` must read only the refusal (run 51153530198 named the setup lines unexplained)."""
        setup = ("python-venv: building the pinned numpy venv (once) at /cache/py3.12-abc\n"
                 "widget store: warming the cache (first use)\n")  # any tool's chatter, known or not
        refusal = ("design rules: refusing to record a rise -- no trailer admits one of mixed; cut the code back"
                   " (or keep it as a dated row of its exception table):\n  - mixed scripts/a.py:f raised <=0 -> 3\n")

        class Refusing(Judges):
            def captured(self, command: tool_process.Command) -> tool_process.Captured:
                argv = list(command.argv)
                if any(os.path.basename(word) == "py-quality-report" for word in argv):
                    return tool_process.Captured(0, "py quality: wrote the baseline\n", setup)
                if any(os.path.basename(word) == "design_check.py" for word in argv):
                    return tool_process.Captured(1, "", setup + refusal)
                return super().captured(command)

        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = library_parity.update("after", Refusing(), {"HOME": "/h"}, tool_files.Files.in_memory("/work"))
        self.assertEqual(1, code)
        self.assertEqual(refusal, out.getvalue() + err.getvalue())

    def test_a_call_off_the_contract_names_no_call(self) -> None:
        for argv in (["rows", "after"], ["verdict", "sideways", "A..B"], ["update", "before", "extra"], []):
            self.assertIsNone(library_parity.parse(argv), argv)

    def test_a_call_on_the_contract_names_its_verb_side_and_argument(self) -> None:
        self.assertEqual(library_parity.Call("verdict", "before", "A..B"), library_parity.parse(["verdict", "before", "A..B"]))
        self.assertEqual(library_parity.Call("update", "after", ""), library_parity.parse(["update", "after"]))

    def test_a_measure_that_read_nothing_is_named_not_compared(self) -> None:
        self.assertEqual(["b.tsv"], library_parity.empty_files({"a.tsv": ["x"], "b.tsv": []}))

    def test_baselines_are_named_one_a_line(self) -> None:
        out = io.StringIO()
        with redirect_stdout(out):
            library_parity.contract(["baselines"], cast(tool_git.Git, None), tool_files.Files.in_memory("/work"))
        self.assertEqual(list(library_parity.BASELINES), out.getvalue().split())

    def test_every_range_is_in_exactly_one_shard(self) -> None:
        ranges = [f"{n:040x}^..{n:040x}" for n in range(60)]
        for count in (1, 3, 4):
            with self.subTest(count=count):
                owners = [[i for i in range(count) if library_parity.in_shard(r, (i, count))] for r in ranges]
                self.assertTrue(all(len(o) == 1 for o in owners))
                self.assertEqual(count, len({o[0] for o in owners}))

    def test_a_shard_spec_off_the_shape_could_not_measure(self) -> None:
        for text in ("3/3", "x", "1/0", "-1/3", ""):
            with self.subTest(text=text), self.assertRaises(library_parity.CouldNotMeasure):
                library_parity.parse_shard(text)

    def test_shard_fixtures_keep_comments_and_the_rows_of_their_shard_and_the_shards_cover_the_file(self) -> None:
        rows = [f"fx{n}\t{n:040x}^..{n:040x}\theld" for n in range(9)]
        text = "# header\n" + "\n".join(rows) + "\n"
        shards = [library_parity.shard_fixtures(text, (i, 3)) for i in range(3)]
        self.assertTrue(all(s.startswith("# header\n") for s in shards))
        self.assertEqual(sorted(rows), sorted(line for s in shards for line in s.splitlines() if not line.startswith("#")))

    def test_a_range_outside_the_named_shard_is_skipped_and_none_without_one(self) -> None:
        ranges = [f"{n:040x}^..{n:040x}" for n in range(30)]
        skipped = [r for r in ranges if library_parity.outside_shard(r, {"PARITY_SHARD": "0/3"})]
        self.assertEqual([r for r in ranges if not library_parity.in_shard(r, (0, 3))], skipped)
        self.assertTrue(0 < len(skipped) < len(ranges))
        self.assertFalse(any(library_parity.outside_shard(r, {}) for r in ranges))


def workflow_text() -> str:
    root = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    with open(os.path.join(root, ".github", "workflows", "library-parity.yml"), encoding="utf-8") as workflow:
        return workflow.read()


def workflow_step(name: str) -> str:
    """The text of library-parity.yml's step `name`."""
    steps = workflow_text().split("- name: ")
    return next(step for step in steps if step.startswith(name + "\n"))


class WorkflowDeclaresDifferences(unittest.TestCase):
    """A release that changes the measure moves rows, verdicts and baselines: each comparison of the workflow reads movies'
    declared differences, or a declared change can never pass its Verdicts or Baselines step."""

    def test_rows_verdicts_and_baselines_all_read_the_expected_differences(self) -> None:
        for name in ("Rows", "Verdicts", "Baselines"):
            with self.subTest(step=name):
                self.assertIn("--expected parity/expected-diff.tsv", workflow_step(name))

    def test_every_stage_is_a_job_of_its_own_and_one_report_fails_when_any_failed(self) -> None:
        """One run reports every stage: a release that changes the measure once took four rounds, each red stage hiding the next.
        So no stage needs another (only the plan's tag), and the report job runs always and reads each stage's result."""
        text = workflow_text()
        for job in ("rows", "verdicts", "baselines"):
            with self.subTest(job=job):
                self.assertIn(f"    {job}:\n        needs: plan\n", text)
        report = text[text.index("    report:"):]
        self.assertIn("needs: [plan, rows, verdicts, baselines]", report)
        self.assertIn("if: ${{ always() }}", report)

    def test_no_stage_waits_for_the_one_measure_runner(self) -> None:
        """The weekly mutation shards hold `movies-measure` for a day: parity queued 56-77 minutes behind them (2026-12-30)."""
        runners = [line.strip() for line in workflow_text().splitlines() if line.strip().startswith("runs-on:")]
        self.assertEqual(5, len(runners))  # plan, rows, verdicts, baselines, report
        self.assertEqual({"runs-on: ubuntu-26.04"}, set(runners))

    def test_the_plan_job_refuses_a_tag_no_stage_could_vendor(self) -> None:
        """#83 ran v0.60.0, older than a vendored path: five jobs each failed on it, none saying why in its error line."""
        text = workflow_text()
        self.assertIn("scripts/ratchets-library vendorable", text[text.index("    plan:"):text.index("    rows:")])

    def test_the_candidate_tag_is_resolved_once_by_the_plan_job(self) -> None:
        text = workflow_text()
        self.assertEqual(1, text.count("git clone"))
        self.assertNotIn("inputs.tag", text.split("    rows:")[1])

    def test_verdicts_shard_the_ranges_and_the_fixtures_alike_and_cover_every_shard(self) -> None:
        verdicts = workflow_step("Verdicts")
        self.assertIn("shard-fixtures parity/fixtures.tsv", verdicts)
        text = workflow_text()
        count = int(re.search(r"PARITY_SHARD: \$\{\{ matrix.shard \}\}/(\d+)", text).group(1))  # type: ignore[union-attr]
        self.assertEqual(list(range(count)), [int(n) for n in re.search(r"shard: \[([\d, ]+)\]", text).group(1).split(",")])  # type: ignore[union-attr]

    def test_parity_runs_only_on_a_bump_and_judges_ten_ranges_beside_the_fixtures(self) -> None:
        """Much simpler, much faster (the owner, 2026-12-22): a bump dispatches the check, nothing runs it nightly, and Verdicts
        judge the curated fixtures plus the 10 newest ranges -- 200 took ~55 of each run's ~65 minutes, and a measure change
        moves every range alike."""
        text = workflow_text()
        self.assertNotIn("schedule:", text)
        self.assertNotIn("repository_dispatch", text)
        verdicts = next(step for step in text.split("- name: ") if step.startswith("Verdicts\n"))
        self.assertIn("--count 10 --fixtures", verdicts)

if __name__ == "__main__":
    unittest.main()
