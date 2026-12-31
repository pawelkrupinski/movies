#!/usr/bin/env python3
"""The stamp carry's reads and writes over the Context's seams: in-memory files, a scripted runner for git, gh and the
children it starts, and a recording sleeper. The black-box suite (identity_stamp_carry_test.py) runs the real tool over real
repositories; this one pins what each part asks of its seam, with no disk, no process and no wait."""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Callable, Dict, List, Optional

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in (".", "lib", "ci")]
from identity_stamp_carry_context import Context  # noqa: E402
import identity_stamp_carry_proof as proof  # noqa: E402
import identity_stamp_carry_published as published  # noqa: E402
import identity_stamp_carry_ranges as ranges  # noqa: E402
import identity_stamp_carry_rows as rows  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from vcs import tool_github  # noqa: E402

BASE, HEAD, OTHER = "1" * 40, "2" * 40, "3" * 40
CACHE = "/cache"
DIGEST = "a" * 64
Answer = Callable[[tool_process.Command], Optional[tool_process.Captured]]


class ScriptedRunner:
    """Answers each command by its arguments (git's after `-C .`), or by `fallback`; remembers every command."""

    def __init__(self) -> None:
        self.git: Dict[tuple[str, ...], str] = {}
        self.other: List[Answer] = []
        self.commands: List[List[str]] = []

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        argv = list(command.argv)
        self.commands.append(argv)
        if argv[0] == "git":
            return tool_process.Captured(0, self.git.get(tuple(argv[5:]), ""), "")
        for answer in self.other:
            done = answer(command)
            if done is not None:
                return done
        raise AssertionError(argv)

    def run(self, command: tool_process.Command) -> int:
        raise AssertionError(command.argv)


class Slept:
    def __init__(self) -> None:
        self.seconds: List[float] = []

    def __call__(self, seconds: float) -> None:
        self.seconds.append(seconds)


def context(files: Files, runner: ScriptedRunner, slept: Slept, **env: str) -> Context:
    environment = {"KINOWO_IDENTITY_CACHE": CACHE, **env}
    return Context(files, tool_git.Git(runner, environment, "."), tool_github.GitHub(runner, environment, files, "gh"), runner,
                   environment, slept, "/usr/bin/python3", "/tools")


class ContextTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory("/repo")
        self.runner = ScriptedRunner()
        self.slept = Slept()
        self.ctx = context(self.files, self.runner, self.slept)

    def patch_ids(self, *pairs: tuple[str, str, str]) -> None:
        for base, head, patch_id in pairs:
            self.runner.git[("diff", "--binary", base, head)] = f"diff {base}..{head}"
        ids = {f"diff {b}..{h}": p for b, h, p in pairs}
        original = self.runner.capture

        def capture(command: tool_process.Command) -> tool_process.Captured:
            if "patch-id" in command.argv:
                return tool_process.Captured(0, f"{ids[command.input or '']} 0000\n", "")
            return original(command)
        self.runner.capture = capture  # type: ignore[method-assign]

    def test_a_cached_verdict_is_read_from_the_identity_cache_and_none_is_empty(self) -> None:
        self.assertEqual("", published.cached_verdict(self.ctx, HEAD, BASE))
        self.files.write_text(f"{CACHE}/what-if-verdicts/{HEAD}-{BASE}.tsv", "pl\tdone\r\nde\tdone\n")
        self.assertEqual("pl\tdone\nde\tdone\n", published.cached_verdict(self.ctx, HEAD, BASE))   # open()'s universal newlines

    def test_write_ranges_starts_the_file_with_its_header_and_appends_only_the_ranges_it_lacks(self) -> None:
        self.patch_ids((BASE, HEAD, "p" * 40), (BASE, OTHER, "q" * 40))
        self.runner.git[("rev-list", "--count", "--first-parent", f"{BASE}..{HEAD}")] = "3\n"
        self.runner.git[("rev-list", "--count", "--first-parent", f"{BASE}..{OTHER}")] = "5\n"
        ranges.write_ranges(self.ctx, "ranges.tsv", {(BASE, HEAD)})
        ranges.write_ranges(self.ctx, "ranges.tsv", {(BASE, HEAD), (BASE, OTHER)})
        text = self.files.read_text("ranges.tsv")
        self.assertTrue(text.startswith(ranges.RANGES_HEADER))
        self.assertEqual([f"{BASE}\t{HEAD}\t3\t{'p' * 40}", f"{BASE}\t{OTHER}\t5\t{'q' * 40}"],
                         [line for line in text.splitlines() if not line.startswith("#")])

    def test_write_rows_appends_the_table_and_copies_the_record_the_what_if_ran_under(self) -> None:
        self.patch_ids((BASE, HEAD, "p" * 40))
        self.runner.git[("rev-list", "--count", "--first-parent", f"{BASE}..{HEAD}")] = "1\n"
        self.files.write_text(f"{CACHE}/what-if-verdicts/{OTHER}-{BASE}.tsv", "pl\tdone\n")
        row = proof.Row("identity-rules", DIGEST, "b" * 64, "what-if", BASE, HEAD)
        written = rows.write_rows(self.ctx, "test/table.tsv", [row], {(BASE, HEAD): (BASE, OTHER)})
        self.assertEqual(f"{row.line()}\n", self.files.read_text("test/table.tsv"))
        self.assertEqual(["test/table.tsv", "test/identity-stamp-carry-ranges.tsv", f"{published.VERDICTS}/{HEAD}-{BASE}.tsv"], written)
        self.assertEqual(f"pl\tdone\npatch-id\t{'p' * 40}\t{OTHER}\t{BASE}\n", self.files.read_text(written[2]))

    def test_the_newest_record_of_the_very_diff_is_found_by_patch_id_among_the_cache_s_records(self) -> None:
        self.patch_ids((BASE, HEAD, "p" * 40), (BASE, OTHER, "p" * 40), ("4" * 40, "5" * 40, "z" * 40))
        for name in (f"{OTHER}-{BASE}", f"{'5' * 40}-{'4' * 40}", "notes", ".hidden-x"):
            self.files.write_text(f"{CACHE}/what-if-verdicts/{name}.tsv", "")
        for sha in (BASE, OTHER, "4" * 40, "5" * 40):
            self.runner.other.append(lambda c, sha=sha: tool_process.Captured(0, "", "") if c.argv[-1:] == [f"{sha}^{{commit}}"] else None)
        self.assertEqual((BASE, OTHER), rows.range_verdict(self.ctx, BASE, HEAD))

    # 2026-12-31: the shared clone had become a partial one, where git asks the remote for a missing object: ~10 s a record
    # whose commits are long gone, and every land lost its 900 s here
    def test_a_record_s_commits_are_looked_for_in_this_clone_only_never_fetched(self) -> None:
        self.patch_ids((BASE, HEAD, "p" * 40), (BASE, OTHER, "p" * 40))
        self.files.write_text(f"{CACHE}/what-if-verdicts/{OTHER}-{BASE}.tsv", "")
        rows.range_verdict(self.ctx, BASE, HEAD)
        looked = [c for c in self.runner.commands if "cat-file" in c]
        self.assertEqual([OTHER, BASE], [c[-1].removesuffix("^{commit}") for c in looked])
        for command in looked:
            self.assertIn("--no-lazy-fetch", command[:command.index("cat-file")])

    def test_an_asset_is_downloaded_once_into_the_cache_and_a_held_line_is_served_from_it(self) -> None:
        body = {"lines": ["pl\tdone"], "head": HEAD}

        def download(command: tool_process.Command) -> Optional[tool_process.Captured]:
            argv = list(command.argv)
            if argv[0] != "gh":
                return None
            self.files.write_text(argv[argv.index("-O") + 1], json.dumps(body))
            return tool_process.Captured(0, "", "")
        self.runner.other.append(download)
        name = "what-if-verdict-" + "0" * 32 + ".json"
        self.assertEqual(body, published.fetch_asset(self.ctx, name, "pl\tdone"))
        self.assertEqual(body, published.fetch_asset(self.ctx, name, "pl\tdone"))
        self.assertEqual(1, sum(1 for c in self.runner.commands if c[0] == "gh"))
        self.assertTrue(self.files.is_file(f"{CACHE}/what-if-assets/{name}"))
        self.assertFalse(self.files.exists(f"{CACHE}/what-if-assets/{name}.part"))

    def test_a_publish_waits_by_the_injected_sleeper_between_its_transient_failures(self) -> None:
        self.patch_ids((BASE, HEAD, "p" * 40))
        uploads: List[str] = []

        def gh(command: tool_process.Command) -> Optional[tool_process.Captured]:
            if command.argv[0] != "gh":
                return None
            uploads.append(os.path.basename(str(command.argv[4])))
            return tool_process.Captured(1, "", "HTTP 502") if len(uploads) < 3 else tool_process.Captured(0, "", "")
        self.runner.other.append(gh)
        ctx = context(self.files, self.runner, self.slept, KINOWO_WHAT_IF_PUBLISH_BACKOFF_SECONDS="0.5")
        self.assertEqual(0, published.publish(ctx, HEAD, BASE, "pl", "tools0", "run-1"))
        self.assertEqual([0.5, 1.0], self.slept.seconds)
        self.assertEqual(3, len(uploads))

    def test_the_stamp_maker_and_pure_move_check_run_through_the_runner(self) -> None:
        stamps = "".join(f"{stamp}\t{DIGEST}\n" for stamp in proof.STAMPS)
        self.runner.other.append(lambda c: tool_process.Captured(0, stamps, "") if c.argv[1:2] == ["stamps"] else None)
        self.assertEqual({stamp: DIGEST for stamp in proof.STAMPS}, proof.stamps_of(self.ctx, HEAD))
        self.assertEqual(["/tools/identity-stamp-carry", "stamps", HEAD], self.runner.commands[-1])
        self.runner.other.append(lambda c: tool_process.Captured(1, "", "moved\n") if c.argv[0] == "/usr/bin/python3" else None)
        self.assertEqual([f"scripts/pure-move-check does not call {BASE[:12]}..{HEAD[:12]} PURE (exit 1): moved"],
                         proof.pure_move_refusals(self.ctx, BASE, HEAD))
        self.assertEqual(["/usr/bin/python3", "-I", "-B", "/tools/pure_move_check.py", f"{BASE}..{HEAD}", "--quiet"],
                         self.runner.commands[-1])

    def test_two_different_non_utf8_maker_outputs_are_undecidable_never_equal(self) -> None:
        """Both decode to U+FFFD under errors=replace, so they would read alike: neither may yield stamps."""
        for raw in (b"\xff\xfe", b"\xc3\x28"):
            text = raw.decode("utf-8", errors="replace")
            self.runner.other[:] = [lambda c, t=text: tool_process.Captured(0, "".join(f"{s}\t{DIGEST}\n" for s in proof.STAMPS) + t, "")]
            with self.assertRaisesRegex(proof.Undecidable, "not valid UTF-8"):
                proof.stamps_of(self.ctx, HEAD)
            self.runner.other[:] = [lambda c, t=text: tool_process.Captured(1, "", t)]
            with self.assertRaisesRegex(proof.Undecidable, "not valid UTF-8"):
                proof.stamps_of(self.ctx, HEAD)


if __name__ == "__main__":
    unittest.main()
