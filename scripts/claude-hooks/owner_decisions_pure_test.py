#!/usr/bin/env python3
"""scripts/claude-hooks/owner-decisions and root-checkout-guard: their pure decisions, loaded as modules (the tools have no .py)."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))


def load(name: str) -> ModuleType:
    loader = importlib.machinery.SourceFileLoader(name.replace("-", "_"), os.path.join(HERE, name))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


decisions = load("owner-decisions")
guard = load("root-checkout-guard")
ASK = {"block": "b1", "q": "Q?", "how": "! decide", "keys": ["k"]}


class UnseenAsksTest(unittest.TestCase):
    def test_a_new_ask_is_shown_and_stamped(self) -> None:
        state, shown = decisions.unseen_asks([ASK], {}, 100.0)
        self.assertEqual(([ASK], 100.0), (shown, state["b1"]["at"]))

    def test_an_ask_shown_a_moment_ago_with_the_same_question_is_left_out_and_the_state_unchanged(self) -> None:
        state0 = decisions.unseen_asks([ASK], {}, 100.0)[0]
        state, shown = decisions.unseen_asks([ASK], state0, 101.0)
        self.assertEqual(([], state0), (shown, state))

    def test_a_changed_question_or_a_lapsed_reminder_shows_it_again_and_the_input_state_is_not_mutated(self) -> None:
        state0 = decisions.unseen_asks([ASK], {}, 100.0)[0]
        self.assertEqual([dict(ASK, q="Q2?")], decisions.unseen_asks([dict(ASK, q="Q2?")], state0, 101.0)[1])
        self.assertEqual([ASK], decisions.unseen_asks([ASK], state0, 100.0 + decisions.REMIND_SECONDS + 1)[1])
        self.assertEqual(100.0, state0["b1"]["at"])


class WhatChangedTest(unittest.TestCase):
    BEFORE = {"branch": "main", "status": [" M a"]}

    def test_nothing_new_says_nothing(self) -> None:
        self.assertEqual([], guard.what_changed(self.BEFORE, "main", {" M a"}, "/r"))

    def test_a_switched_branch_and_new_dirty_paths_are_each_named(self) -> None:
        lines = guard.what_changed(self.BEFORE, "feat", {" M a", "?? b"}, "/r")
        self.assertEqual("switched the ROOT checkout's branch from main to feat -- switch it back", lines[0])
        self.assertEqual(["left these paths dirty in the ROOT checkout (/r):", "  ?? b"], lines[1:3])

    def test_more_than_twenty_new_paths_are_cut_with_a_count(self) -> None:
        lines = guard.what_changed(self.BEFORE, "main", {"?? %02d" % i for i in range(25)}, "/r")
        self.assertIn("  ... and 5 more", lines)


class SessionReactionTest(unittest.TestCase):
    def test_a_compaction_or_clear_forgets_and_announces_without_asking_where(self) -> None:
        def never() -> bool:
            raise AssertionError("asked")

        for source in ("compact", "clear"):
            self.assertEqual((True, True), decisions.session_reaction(source, never))

    def test_startup_and_resume_announce_only_in_the_root_checkout(self) -> None:
        for source in ("startup", "resume"):
            self.assertEqual((False, True), decisions.session_reaction(source, lambda: True))
            self.assertEqual((False, False), decisions.session_reaction(source, lambda: False))

    def test_any_other_source_says_nothing_and_never_asks(self) -> None:
        def never() -> bool:
            raise AssertionError("asked")

        self.assertEqual((False, False), decisions.session_reaction("other", never))


if __name__ == "__main__":
    unittest.main()
