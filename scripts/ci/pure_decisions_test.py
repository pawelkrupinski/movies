#!/usr/bin/env python3
"""The pure decisions split out of runner-side tools (no_network, sbt_guard, order_preflight, start_mongo_replset,
start_local_mongo, identity_takes_check_head, recording_health, allow_list_rules, ci_row_scope): each over values already
read, so a case needs no runner, network or disk.

    python3 scripts/ci/pure_decisions_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in (".", "../lib", "../local-mirror")]
import allow_list_rules  # noqa: E402
import ci_row_scope  # noqa: E402
import identity_takes_check_head as head  # noqa: E402
import no_network  # noqa: E402
import order_preflight  # noqa: E402
import recording_health  # noqa: E402
import sbt_guard  # noqa: E402
import start_local_mongo  # noqa: E402
import start_mongo_replset  # noqa: E402


class ModeFor(unittest.TestCase):
    def test_unforced_takes_the_first_allowed_probing_in_order(self) -> None:
        asked: list[str] = []

        def probe(name: str, answer: bool):
            return lambda: asked.append(name) or answer

        self.assertEqual("sandbox", no_network.mode_for("", probe("netns", False), probe("sandbox", True)))
        self.assertEqual(["netns", "sandbox"], asked)
        self.assertEqual("proxy", no_network.mode_for("", lambda: False, lambda: False))

    def test_forced_mode_is_probed_only_for_itself(self) -> None:
        def never() -> bool:
            raise AssertionError("probed")

        self.assertEqual("proxy", no_network.mode_for("proxy", never, never))
        self.assertEqual("netns", no_network.mode_for("netns", lambda: True, never))
        with self.assertRaises(no_network.ModeError) as refused:
            no_network.mode_for("sandbox", never, lambda: False)
        self.assertEqual(1, refused.exception.code)
        with self.assertRaises(no_network.ModeError) as unknown:
            no_network.mode_for("tor", never, never)
        self.assertEqual(64, unknown.exception.code)


class RetryPlan(unittest.TestCase):
    URL = "https://repo1.maven.org/maven2/a.pom"

    def test_ordinary_download_failure_keeps_the_backoff(self) -> None:
        step, line = sbt_guard.retry_plan(None, None, 300, 30)
        self.assertEqual(30, step)
        self.assertIn("running it again in 30s", line)

    def test_a_longer_retry_after_wins_within_the_limit(self) -> None:
        self.assertEqual(120, sbt_guard.retry_plan(self.URL, 120, 300, 30)[0])
        self.assertEqual(300, sbt_guard.retry_plan(self.URL, 9999, 300, 30)[0])
        self.assertEqual(30, sbt_guard.retry_plan(self.URL, 5, 300, 30)[0])

    def test_no_retry_after_says_none(self) -> None:
        step, line = sbt_guard.retry_plan(self.URL, None, 300, 60)
        self.assertEqual(60, step)
        self.assertIn("repo1.maven.org rate-limited", line)
        self.assertIn("Retry-After: none", line)


class DeviceProblems(unittest.TestCase):
    def test_a_booted_device_has_none(self) -> None:
        self.assertEqual([], order_preflight.device_problems("device", "1"))

    def test_each_failure_is_named(self) -> None:
        self.assertEqual(["adb sees no device (state: none)",
                          "the emulator has not finished booting (sys.boot_completed=unset)"],
                         order_preflight.device_problems("", ""))
        self.assertEqual(["the emulator has not finished booting (sys.boot_completed=0)"],
                         order_preflight.device_problems("device", "0"))


class FatalReason(unittest.TestCase):
    def test_first_fatal_message_else_last_line(self) -> None:
        log = 'x\n{"s":"F","msg":"Terminating"}\n{"s":"F","msg":"later"}\nlast\n'
        self.assertEqual('"msg":"Terminating"', start_mongo_replset.fatal_reason(log))
        self.assertEqual("last", start_mongo_replset.fatal_reason("x\nlast\n"))
        self.assertEqual("no log", start_mongo_replset.fatal_reason(""))


class NewestFormula(unittest.TestCase):
    def test_newest_mongodb_community_formula(self) -> None:
        listed = ["wget", "mongodb-community@7.0", "mongodb-community@8.0", "mongodb-community@6.0"]
        self.assertEqual("mongodb-community@8.0", start_local_mongo.newest_formula(listed))
        self.assertEqual("", start_local_mongo.newest_formula(["wget"]))


class SessionReadings(unittest.TestCase):
    def test_took_seconds_and_population_lines_through_colour_codes(self) -> None:
        log = "\x1b[32m[success] Total time: 12 s\x1b[0m\nnoise\n[success] Total time: 7 s\nkind=identity.population_flips a=1\n"
        took, population = head.session_readings(log)
        self.assertEqual(["12", "7"], took)
        self.assertEqual(["kind=identity.population_flips a=1"], population)


class EntryPaths(unittest.TestCase):
    def test_only_entry_files_as_paths(self) -> None:
        walked = [("c", ["a.entry", "b.txt"]), ("c/d", ["e.entry"])]
        self.assertEqual(["c/a.entry", "c/d/e.entry"], recording_health.entry_paths(walked))


class RegistryPaths(unittest.TestCase):
    def test_skips_blank_and_comment_lines(self) -> None:
        self.assertEqual(["a.tsv", "b.tsv"], allow_list_rules.registry_paths("# why\n\n  a.tsv \n  # x\nb.tsv\n"))


class NotAPushReason(unittest.TestCase):
    def test_pull_request_dispatch_and_push(self) -> None:
        self.assertEqual("a pull request", ci_row_scope.not_a_push_reason("1", "abc"))
        self.assertEqual("not a push (a dispatch)", ci_row_scope.not_a_push_reason("", ""))
        self.assertEqual("not a push (a dispatch)", ci_row_scope.not_a_push_reason("", ci_row_scope.ZERO))
        self.assertEqual("", ci_row_scope.not_a_push_reason("", "a" * 40))


if __name__ == "__main__":
    unittest.main()
