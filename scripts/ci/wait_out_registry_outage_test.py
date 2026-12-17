#!/usr/bin/env python3
"""wait_out_registry_outage.py around a fake `docker` (logs in on cue, or meets the registry gone the way Main #2906's
publish did) and a fake `curl` (the registry's /v2/ answers, one per probe, the last repeating)."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import Dict, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import wait_out_registry_outage  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/wait_out_registry_outage.py")
HOST = "registry.example"
COMMAND = ["docker", "login", HOST, "-u", "ci", "--password-stdin"]
# FAKE_DOCKER: `ok`; `refused-once` -- the first call meets Caddy restarting (Main #2906), later ones succeed;
# `refused` -- every call does; `other-host` -- refused by some other host; `broken` -- fails on its own.
DOCKER = """
import os
mode = env["FAKE_DOCKER"]
first = not os.path.exists("called.once")
open("called.once", "w").close()
refused = 'Error response from daemon: Get "https://{}/v2/": dial tcp 2.28.47.31:443: connect: connection refused'
if mode == "refused" or (mode == "refused-once" and first):
    err(refused.format("registry.example"))
    exit(1)
if mode == "other-host":
    err(refused.format("mirror.gcr.io"))
    exit(1)
if mode == "broken":
    err("ERROR: registry.example/movies-web:abc123: not found")
    exit(1)
out("Login Succeeded")
"""
CURL = """
import os
answers = env["FAKE_ANSWERS"].split()
n = int(open("probes").read()) if os.path.exists("probes") else 0
open("probes", "w").write(str(n + 1))
out(answers[min(n, len(answers) - 1)], end="")
"""
ENV: Dict[str, Optional[str]] = {"IMAGE_PUSH_WAIT_SECONDS": "5", "IMAGE_PUSH_POLL_SECONDS": "0"}


class WaitOutRegistryOutageTest(cli_harness.ToolCase):
    TOOL = TOOL

    def wrapped(self, docker: str, answers: str = "200") -> cli_harness.Done:
        self.fakes.program("docker", DOCKER)
        self.fakes.program("curl", CURL)
        return self.run_tool(HOST, "--", *COMMAND, env={**ENV, "FAKE_DOCKER": docker, "FAKE_ANSWERS": answers})

    def test_a_command_that_succeeds_runs_once_and_probes_nothing(self) -> None:
        done = self.wrapped("ok")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([COMMAND[1:]], self.fakes.calls("docker"))
        self.assertIn("Login Succeeded", done.stdout)
        self.assertEqual([], self.fakes.calls("curl"))

    def test_a_command_that_met_the_registry_restarting_waits_for_it_and_runs_once_more(self) -> None:
        done = self.wrapped("refused-once", answers="000 000 401")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([COMMAND[1:], COMMAND[1:]], self.fakes.calls("docker"))
        self.assertEqual(3, len(self.fakes.calls("curl")))
        self.assertIn(f"https://{HOST}/v2/", self.fakes.calls("curl")[0])
        self.assertIn(f"lost {HOST} (connection refused): it answers 000, waiting for it", done.stdout)
        # The reason depends on the UTC time of day (the real clock here): WhyGoneTest pins it.
        self.assertIn(f"::warning::lost {HOST}: connection refused -- the image registry was ", done.stdout)

    def test_a_registry_still_gone_at_the_deadline_fails_naming_it(self) -> None:
        done = self.wrapped("refused", answers="000")
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(1, len(self.fakes.calls("docker")))
        self.assertIn(f"::error::lost {HOST}: connection refused, and it still answered 000 after 5 s", done.stdout)

    def test_any_other_failure_is_the_verdict_as_it_stands(self) -> None:
        for mode in ("broken", "other-host"):
            with self.subTest(mode):
                self.fakes.clear()
                if os.path.exists(os.path.join(self.work, "called.once")):
                    os.remove(os.path.join(self.work, "called.once"))
                done = self.wrapped(mode)
                self.assertEqual(1, done.code, done.output)
                self.assertEqual(1, len(self.fakes.calls("docker")))
                self.assertEqual([], self.fakes.calls("curl"))


class WhyGoneTest(unittest.TestCase):
    """The reason given for an outage is chosen by an injected clock: 04:00 <= UTC time of day < 04:20 is the prune."""
    DAY = 1_700_000_000 - 1_700_000_000 % 86400  # a UTC midnight

    def reason(self, hour: int, minute: int, second: int = 0) -> str:
        return wait_out_registry_outage.why_gone(self.DAY + hour * 3600 + minute * 60 + second)

    def test_inside_the_prune_window_it_names_the_prune(self) -> None:
        for moment in ((4, 0, 0), (4, 10, 0), (4, 19, 59)):
            with self.subTest(moment):
                self.assertIn("daily 04:00 UTC registry-prune", self.reason(*moment))

    def test_outside_the_prune_window_it_does_not(self) -> None:
        for moment in ((3, 59, 59), (4, 20, 0), (12, 0, 0), (0, 0, 0)):
            with self.subTest(moment):
                self.assertIn("down or restarting", self.reason(*moment))


class FakeRegistry:
    """wait_out_registry_outage.Registry over tables: what the command says each run, what the registry answers each probe."""

    def __init__(self, runs, answers):
        self.runs = list(runs)
        self.answers = list(answers)
        self.ran = 0
        self.slept = []
        self.now = 0.0

    def execute(self, command):
        self.ran += 1
        return self.runs.pop(0)

    def probe(self, host):
        return self.answers.pop(0) if len(self.answers) > 1 else self.answers[0]

    def monotonic(self):
        self.now += 5.0
        return self.now

    def sleep(self, seconds):
        self.slept.append(seconds)


class OutageDecisions(unittest.TestCase):
    def main(self, registry, argv=("reg.example", "--", "docker", "login")):
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import wait_out_registry_outage
        with contextlib.redirect_stdout(io.StringIO()) as out:
            code = wait_out_registry_outage.main(list(argv), lambda: 0.0, registry)
        return code, out.getvalue()

    def test_a_command_that_passed_or_failed_for_another_reason_is_not_run_again(self):
        passed = FakeRegistry([(0, "ok")], ["200"])
        self.assertEqual((0, 1), (self.main(passed)[0], passed.ran))
        other = FakeRegistry([(3, "denied: reg.example")], ["200"])
        self.assertEqual((3, 1), (self.main(other)[0], other.ran))

    def test_a_lost_registry_is_waited_for_and_the_command_run_once_more(self):
        registry = FakeRegistry([(1, "dial reg.example: connection refused"), (0, "ok")], ["503", "000", "401"])
        code, out = self.main(registry)
        self.assertEqual((0, 2, [15.0, 15.0]), (code, registry.ran, registry.slept))
        self.assertIn("running once more", out)

    def test_a_registry_still_gone_at_the_deadline_fails_with_the_commands_status(self):
        registry = FakeRegistry([(7, "reg.example: i/o timeout")], ["000"])
        code, out = self.main(registry)
        self.assertEqual((7, 1), (code, registry.ran))
        self.assertIn("still answered 000", out)

if __name__ == "__main__":
    unittest.main()
