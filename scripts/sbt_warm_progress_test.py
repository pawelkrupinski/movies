"""scripts/sbt-warm, black-box (ported from sbt-warm-test.sh; sbt is a stub, sbt_warm_fixture.py):
NO PROGRESS -- a busy or winding-down client is no stall while one only spawning short-lived children is.
Run: python3 scripts/sbt_warm_progress_test.py
"""
# script-test-stress: clients and polls racing a loaded machine's clock (Order independence #74; f69ccf47f, d56231908)
from __future__ import annotations

import os
import sys
import unittest
from typing import Mapping, Optional

from sbt_warm_stall_fixture import BUSY, WINDING, SLOW_PS, StallCase


class CpuProgressTest(unittest.TestCase):
    """The CPU judgement of the poll: per process, so a child that ended takes no progress from the ones still working."""

    def test_a_child_that_ended_takes_no_cpu_progress_from_the_ones_still_working(self) -> None:
        sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
        from sbt_warm import sbt_warm_client
        probe = _Probe(sbt_warm_client, type("S", (), {"need": 100})())
        # pid 1 ended with 300 centis, pid 2 used 110 more, pid 3 is new: the live sum fell 310 -> 125
        self.assertTrue(probe.progressed({1: 300, 2: 10}, {2: 120, 3: 5}, [1, 2], [2, 3]))


class _Probe:
    def __init__(self, module: object, settings: object) -> None:
        self.settings = settings
        self.progressed = lambda *a: module.Watch.progressed(self, *a)  # type: ignore[attr-defined]
        self.moving = lambda before, pids: False


class ProgressTest(StallCase):
    def busy_call(self, bound: str, env: Optional[Mapping[str, str]] = None) -> str:
        done = self.warm(self.stall, "compile",
                         env={"KINOWO_SBT_WARM_STALL_SECONDS": bound, "KINOWO_STALL_CPU_CENTIS": "10", **(env or {})})
        said = f"{done.code} {done.stdout.strip()}"
        self.said = done.stderr
        return said if said == "0 done" else f"{said} | sbt-warm said: {done.stderr}"

    def test_a_command_busy_past_the_bound_is_no_stall_and_touches_the_progress_file(self) -> None:
        self.stub(BUSY)
        listing = self.shimmed("slow-listing", '#!/usr/bin/env bash\ncase " $* " in *" -axo pid=,ppid= "*) sleep 2.5 ;; '
                                               'esac\nexec @PS@ "$@"\n')
        self.assertEqual("0 done", self.busy_call("2", {"KINOWO_PROGRESS_FILE": self.path("progress"), "PATH": listing}))
        # 2026-11-30: once under load the file was missing after "0 done" (not reproduced at --stress 24 --burn 36):
        # what sbt-warm said (a stall and its retry, a vanished server) names the path it took.
        self.assertTrue(os.path.exists(self.path("progress")), f"no progress file; sbt-warm said: {self.said}")

    def test_a_client_ending_is_no_stall_even_while_a_poll_measures_it(self) -> None:
        self.stub(BUSY)
        self.assertEqual("0 done", self.busy_call("1"))
        self.stub(WINDING)
        self.assertEqual("0 done", self.busy_call("1", {"PATH": self.shimmed("slow-ps", SLOW_PS)}))

    def test_a_client_that_only_spawns_short_lived_children_is_a_stall(self) -> None:
        self.stub('#!/usr/bin/env bash\necho $$ >> "@S@/hung"; while :; do sleep 0.3; done\n')
        measure = self.shimmed("slow-measure", '#!/usr/bin/env bash\ncase " $* " in *" -o time= "*) sleep 0.6 ;; esac\n'
                                               'exec @PS@ "$@"\n')
        done = self.warm(self.stall, "compile", env={"KINOWO_SBT_WARM_STALL_SECONDS": "2", "PATH": measure})
        self.assertEqual(75, done.code, done.output)
        self.assertRegex(done.stderr, r"(?m)^sbt-warm STALLED: compile")
        self.assertEqual(0, self.left_running())


if __name__ == "__main__":
    unittest.main()
