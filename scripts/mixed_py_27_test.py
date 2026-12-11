#!/usr/bin/env python3
"""The pure decisions that batch 27 of the `mixed` split took out of functions that also did IO: the revision's paths
not read yet, the pinned directory identity-slice named, the screenshot tool's start-up refusals and render plan, the
mutation run's plan, the listing history's takes section and spellings, the emitted slice directories, the agents with
time, the agent-time project slug, the verdict rows checked and the ablation chunk's countries.

    python3 scripts/mixed_py_27_test.py
"""
from __future__ import annotations

import datetime
import importlib.util
import os
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import agent_time  # noqa: E402
import identity_rule_ablation as ablation  # noqa: E402
import identity_slice_cli_drift_values as drift_values  # noqa: E402
import identity_slice_refresh as refresh  # noqa: E402
import land_precheck  # noqa: E402
import listing_history as history  # noqa: E402
import mutation_check  # noqa: E402
import shell_py_progress as progress  # noqa: E402
import unmatched_census as census  # noqa: E402
from code_tools.touched_tree import Failed  # noqa: E402


def load(path: str, name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "..", path))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class TreeReadsTest(unittest.TestCase):
    def test_only_the_paths_present_and_not_read_are_unread(self) -> None:
        self.assertEqual(["b"], progress.unread_paths(["a", "b", "gone"], {"a": "x"}, {"a", "b"}))

    def test_the_texts_are_those_read_in_the_paths_order(self) -> None:
        self.assertEqual({"b": "2", "a": "1"}, progress.texts_of(["b", "a", "c"], {"a": "1", "b": "2"}))


class PinnedTest(unittest.TestCase):
    PINNED = "--emit-case: 1 listing(s) pinned in /x/uk-a-0000 (IdentitySliceCasesSpec replays it):\n"

    def test_one_existing_directory_is_the_answer(self) -> None:
        self.assertEqual(("/x/uk-a-0000", "", ""), refresh.reading_of_pins(self.PINNED, lambda _: True))

    def test_a_directory_that_does_not_exist_is_a_refusal(self) -> None:
        pinned, why, note = refresh.reading_of_pins(self.PINNED, lambda _: False)
        self.assertEqual(("", ""), (pinned, note))
        self.assertIn("named no pinned directory", why)

    def test_two_pins_are_a_refusal_that_never_asks_the_filesystem(self) -> None:
        def never(_: str) -> bool:
            raise AssertionError("asked")
        _, why, _ = refresh.reading_of_pins(self.PINNED + self.PINNED.replace("0000", "0001"), never)
        self.assertIn("pinned as 2 slices", why)

    def test_a_refusal_of_emit_case_says_its_lines_on_stderr(self) -> None:
        out = "noise\n--emit-case REFUSED for key X | Y: judge them first\n"
        _, why, note = refresh.reading_of_pins(out, lambda _: True)
        self.assertIn("refused to pin it", why)
        self.assertEqual("--emit-case REFUSED for key X | Y: judge them first\n", note)

    def test_nothing_pinned_is_a_refusal(self) -> None:
        self.assertIn("pinned nothing", refresh.reading_of_pins("", lambda _: True)[1])


class StoreGraphicsTest(unittest.TestCase):
    graphics = load("android/scripts/store_graphics.py", "store_graphics_under_test")

    def test_no_icon_is_refused_first(self) -> None:
        self.assertIn("no shared icon", self.graphics.startup_refusal(False, "c", lambda _: False))

    def test_a_chrome_that_does_not_run_is_refused_by_its_path(self) -> None:
        self.assertEqual("no Chrome at /c — set CHROME=<path>", self.graphics.startup_refusal(True, "/c", lambda _: False))

    def test_a_running_chrome_and_an_icon_are_no_refusal(self) -> None:
        self.assertEqual("", self.graphics.startup_refusal(True, "/c", lambda p: p == "/c"))

    def test_the_locales_asked_for_are_rendered_in_silence(self) -> None:
        self.assertEqual((["pl-PL"], ""), self.graphics.render_plan(["pl-PL"]))

    def test_no_locale_asked_for_renders_every_locale_and_says_so(self) -> None:
        locales, said = self.graphics.render_plan([])
        self.assertIn("pl-PL", locales)
        self.assertEqual("feature graphics + icon for every locale", said)


class MutationPlanTest(unittest.TestCase):
    TOUCHED = [("scrapers/A.scala", "a"), ("worker/B.scala", "b"), ("scrapers/C.scala", "c")]

    def test_the_modules_sources_and_specs(self) -> None:
        plan = mutation_check.mutation_plan("scrapers", self.TOUCHED, [("scrapers", "ASpec"), ("worker", "BSpec")], 5, "l")
        self.assertEqual((["scrapers/A.scala", "scrapers/C.scala"], ["ASpec"], ""), tuple(plan))

    def test_no_reaching_spec_is_a_note(self) -> None:
        plan = mutation_check.mutation_plan("scrapers", self.TOUCHED, [("worker", "BSpec")], 5, "l")
        self.assertIn("scrapers: no spec of scrapers reaches", plan.note)

    def test_too_many_specs_fail_naming_the_list(self) -> None:
        with self.assertRaisesRegex(Failed, r"2 specs reach .* over --max-specs 1 \(list: /out/specs.txt\)"):
            mutation_check.mutation_plan("scrapers", self.TOUCHED, [("scrapers", "A"), ("scrapers", "B")], 1, "/out/specs.txt")


class HistoryTest(unittest.TestCase):
    def test_no_change_says_the_window(self) -> None:
        self.assertEqual(["no take change logged for it in the last 7d (lines before 2026-10-14 are text; both are searched)"],
                         history._takes_section([], [], "7d"))

    def test_the_spellings_are_the_logged_and_the_billed_ones(self) -> None:
        class Logged:
            listing = "Logged"
        state = {"traces": [{"listing": {"rawTitle": "Billed"}}, {"listing": None}, {}]}
        self.assertEqual({"Logged", "Billed"}, history._spellings([Logged()], state))  # type: ignore[list-item]
        self.assertEqual({"Logged"}, history._spellings([Logged()], None))  # type: ignore[list-item]


class DriftSliceTest(unittest.TestCase):
    def test_the_emitted_directories_are_the_marked_lines(self) -> None:
        text = "noise\n--emit-slice: /a/b\nx --emit-slice: /no\n--emit-slice: /c\n"
        self.assertEqual(["/a/b", "/c"], drift_values.emitted_slices(text))
        self.assertEqual([], drift_values.emitted_slices(""))


class AgentTimeTest(unittest.TestCase):
    def test_the_slug_is_the_main_checkouts_path_with_dashes(self) -> None:
        self.assertEqual("-Users-me-projects-movies", agent_time.project_slug("/Users/me/projects/movies/.git", lambda: "/x"))

    def test_a_worktree_or_no_git_falls_back_to_the_working_directory_asked_only_then(self) -> None:
        self.assertEqual("-wt-a", agent_time.project_slug("", lambda: "/wt/a"))

        def never() -> str:
            raise AssertionError("asked")
        agent_time.project_slug("/r/.git", never)

    def test_the_roots_are_the_forced_one_or_the_users_temp_roots(self) -> None:
        self.assertEqual(["/f"], agent_time.session_roots("/f", 5))
        self.assertEqual(["/private/tmp/claude-5", "/tmp/claude-5"], agent_time.session_roots(None, 5))
        self.assertEqual(["/private/tmp/claude-5", "/tmp/claude-5"], agent_time.session_roots("", 5))

    def test_with_no_since_every_agent_stays(self) -> None:
        class Timed:
            def __init__(self, seconds: float) -> None:
                self.buckets = {"x": seconds}
        agents = [Timed(0), Timed(2)]
        self.assertEqual(agents, agent_time.timed_since(agents, None))  # type: ignore[arg-type]
        self.assertEqual([agents[1]], agent_time.timed_since(agents, datetime.datetime(2026, 1, 1)))  # type: ignore[arg-type]


class VerdictRowsTest(unittest.TestCase):
    def test_the_header_is_skipped_and_a_short_row_padded(self) -> None:
        header = list(census.VERDICT_COLUMNS)
        rows = census.judged_verdicts([header, ["UK", "f1", "T", "relay"]], "v.tsv")
        self.assertEqual(1, len(rows))
        self.assertEqual("relay", rows[0]["verdict"])

    def test_an_unknown_verdict_ends_the_run_naming_the_file(self) -> None:
        with self.assertRaises(SystemExit) as ended:
            census.judged_verdicts([["UK", "f1", "T", "bogus"]], "v.tsv")
        self.assertIn("v.tsv: unknown verdict 'bogus'", str(ended.exception))


class PrecheckReportTest(unittest.TestCase):
    def test_a_failed_step_shows_the_tail_of_its_detail_and_is_listed(self) -> None:
        detail = "\n".join(f"l{i}" for i in range(50))
        shown = land_precheck.shown_detail("FAIL", detail)
        self.assertEqual("    l10\n", shown[:8])
        self.assertTrue(shown.endswith("    l49\n"))
        self.assertEqual(" lint", land_precheck.marked("FAIL", "FAIL", "lint"))
        self.assertEqual("", land_precheck.marked("UNCHECKED", "FAIL", "lint"))

    def test_a_pass_or_a_blank_detail_shows_nothing(self) -> None:
        self.assertEqual("", land_precheck.shown_detail("PASS", "noise"))
        self.assertEqual("", land_precheck.shown_detail("FAIL", " \n"))


class AblationChunkTest(unittest.TestCase):
    def test_a_chunk_reaching_nothing_wants_every_country(self) -> None:
        self.assertEqual(["de", "uk"], ablation.wanted_countries([], ["de", "uk"]))


if __name__ == "__main__":
    unittest.main()
