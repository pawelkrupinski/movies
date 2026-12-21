#!/usr/bin/env python3
"""The pure steps of scripts/identity_measure_cli*.py: the environment's knobs, a child measure's arguments."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, os.path.join(HERE, "ci"))
sys.path.insert(0, HERE)
import identity_measure_cli_context as context  # noqa: E402
import identity_measure_cli_recordings as recordings  # noqa: E402
from identity_measure_cli_options import Options  # noqa: E402


class KnobsTest(unittest.TestCase):
    def test_the_defaults_when_the_environment_sets_none(self) -> None:
        knobs = context.knobs_of({"HOME": "/h"})
        self.assertEqual((90.0, 30, "gh", "origin", "/h/.cache/kinowo-identity"),
                         (knobs.gh_timeout, knobs.poll, knobs.gh, knobs.remote, knobs.cache))

    def test_each_variable_overrides_its_knob(self) -> None:
        knobs = context.knobs_of({"IDENTITY_MEASURE_GH_TIMEOUT": "5", "IDENTITY_MEASURE_POLL": "2", "KINOWO_GH": "/x/gh",
                                  "IDENTITY_MEASURE_REMOTE": "up", "KINOWO_IDENTITY_CACHE": "/c"})
        self.assertEqual((5.0, 2, "/x/gh", "up", "/c"), (knobs.gh_timeout, knobs.poll, knobs.gh, knobs.remote, knobs.cache))


class ExitCodeTest(unittest.TestCase):
    def test_a_die_is_2_an_exit_its_own_code_and_anything_else_a_signal_130(self) -> None:
        self.assertEqual(2, context.exit_code(context.Die("no")))
        self.assertEqual(3, context.exit_code(context.Exit(3)))
        self.assertEqual(130, context.exit_code(KeyboardInterrupt()))


class OneRecordingArgumentsTest(unittest.TestCase):
    def state(self) -> context.State:
        return context.State(commit="h", base="b")

    def test_the_pinned_recording_is_not_named_and_no_option_is_passed_by_default(self) -> None:
        self.assertEqual(["--head", "h", "--base", "b", "--countries", "pl", "--one-recording"],
                         recordings.one_recording_arguments(Options(), self.state(), "pinned", "pl"))

    def test_a_named_recording_and_the_parent_s_options_are_passed_on(self) -> None:
        o = Options(json=True, timeout_set=True, timeout_min=7, cancel_on_timeout=True, no_what_if="why")
        self.assertEqual(["--head", "h", "--base", "b", "--recording", "9", "--countries", "pl,uk", "--one-recording", "--json",
                          "--timeout", "7", "--cancel-on-timeout", "--no-what-if", "why"],
                         recordings.one_recording_arguments(o, self.state(), "9", "pl,uk"))


if __name__ == "__main__":
    unittest.main()
