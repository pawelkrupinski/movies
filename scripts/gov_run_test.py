#!/usr/bin/env python3
"""scripts/gov-run, black-box (cli_harness), against a fake governor: the command waits until it is admitted (the
governor's own wait, nothing polled here), runs holding the ticket, a gated child rides it (no second ticket, no wait on
its own parent), a red fixer's checkout asks as red, a failing governor is warned about and the command runs all the
same, every ungated path -- KINOWO_GOVERNOR=0, Linux, no agentctl, inside a check (KINOWO_GOV_CPU_HELD) -- runs the
command at once with no call to the governor, and a ticket's measured CPU is recorded for its job. The same cases hold
the shell tool and its Python rewrite. Run: python3 scripts/gov_run_test.py"""
from __future__ import annotations

import os
import re
import sys
import threading
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

LIB = os.path.join(cli_harness.ROOT, "scripts", "lib")
# An agentctl whose governor charges cores: its probe answers as the real one's does; `gov admit` is recorded (by the
# harness), then -- while $GOV_HOLD names a file not there yet (a starved laptop) -- writes <GOV_HOLD>.waiting and blocks
# until it appears, then takes the ticket's lock on the descriptor it was given (7), as the real one does.
GOVERNOR = """[ "$1 $2" = "gov probe" ] && { echo "agentctl governor: admit cores route width"; exit 0; }
[ -z "${GOV_REFUSE:-}" ] || [ "$1 $2" != "gov admit" ] || exit 1
if [ -n "${GOV_HOLD:-}" ] && [ "$1 $2" = "gov admit" ]; then
  echo waiting > "$GOV_HOLD.waiting"
  for _ in $(seq 1 2400); do [ -e "$GOV_HOLD" ] && break; sleep 0.05; done
fi
[ "$1 $2" != "gov admit" ] || python3 -I -B -c 'import fcntl; fcntl.flock(7, fcntl.LOCK_EX | fcntl.LOCK_NB)'
"""
# What a command sees: whether it holds a ticket (descriptor 7 open, named in KINOWO_JVM_SLOT_HELD, its lock held).
PROBE = """
import fcntl, os, sys
held = os.environ.get("KINOWO_JVM_SLOT_HELD", "")
try:
    os.fstat(7)
    riding = bool(held)
except OSError:
    riding = False
if not riding:
    print("none")
else:
    probe = open(held, "a")
    try:
        fcntl.flock(probe, fcntl.LOCK_EX | fcntl.LOCK_NB)
        print("rides free")
    except OSError:
        print("rides held")
"""
BURN = f"""
import sys
sys.path.insert(0, {LIB!r})
from harness import cli_harness
cli_harness.burn_then_idle()
sys.exit(5)
"""


class GovRunTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/gov_run.py", "scripts/gov-run")

    def setUp(self) -> None:
        super().setUp()
        self.governor = self.fakes.script("agentctl", GOVERNOR, shell="/usr/bin/env bash")
        self.probe = self.write("probe.py", PROBE)

    def governed(self, *args: str, cwd: Optional[str] = None, **env: Optional[str]) -> cli_harness.Done:
        """The tool on "the Mac" with the fake governor governing, outside any check's hook or ticket."""
        base = {"KINOWO_GOVERNOR": "1", "KINOWO_GOVERNOR_BIN": self.governor, "KINOWO_JVM_GATE_OS": "Darwin",
                "AGENTCTL_GOV_DIR": self.path("gov"), "KINOWO_GOV_CPU_HELD": None, "KINOWO_GOV_CLASS": None,
                "KINOWO_JVM_SLOT_HELD": None, "AGENTCTL_GOV_WIDTH": None, "KINOWO_GOVERNOR_FEATURES": None}
        return self.run_tool(*args, env={**base, **env}, cwd=cwd)

    def admits(self) -> List[List[str]]:
        return [call for call in self.fakes.calls("agentctl") if call[:2] == ["gov", "admit"]]

    def usages(self) -> List[List[str]]:
        return [call for call in self.fakes.calls("agentctl") if call[:2] == ["gov", "usage"]]

    def test_the_command_waits_until_admitted_then_runs_holding_the_ticket(self) -> None:
        admit = self.path("admit")
        result: List[cli_harness.Done] = []
        script = f"import os; open({self.path('ran')!r}, 'w').close(); os.system('{sys.executable} {self.probe} > {self.path('seen')}')"
        runner = threading.Thread(target=lambda: result.append(self.governed(
            "--job", "script-tests", "--cores", "6", "--mem", "2", "--", sys.executable, "-c", script, GOV_HOLD=admit)))
        runner.start()
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(admit + ".waiting")), "the governor was asked")
        self.assertFalse(os.path.exists(self.path("ran")), "not admitted: the command waits, not started")
        open(admit, "w").close()
        runner.join()
        self.assertEqual(0, result[0].code, result[0].output)
        self.assertTrue(os.path.exists(self.path("ran")))
        self.assertEqual("rides held\n", self.read("seen"))
        self.assertEqual(1, len(self.admits()))
        self.assertRegex(" ".join(self.admits()[0]),
                         r"^gov admit --fd 7 --ticket .* --class agent --mem 2 --label script-tests --pid [0-9]+ "
                         r"--cwd .* --job script-tests --cores 6$")

    def test_a_gated_command_run_by_a_gated_command_rides_its_parents_ticket(self) -> None:
        done = self.governed("--job", "page-tests", "--label", "outer", "--", self.TOOL, "--job", "inner", "--",
                             sys.executable, self.probe)
        self.assertEqual(("rides held\n", 1), (done.stdout, len(self.admits())), done.output)
        self.assertRegex(" ".join(self.admits()[0]), r"--label outer .*--job page-tests$")

    def test_classes_a_red_fixers_checkout_asks_as_red_and_class_is_as_given(self) -> None:
        red = os.path.join(self.work, "movies-wt-red-4242")
        os.makedirs(red)
        self.governed("--job", "backtest", "--", "true", cwd=red)
        self.governed("--class", "measure", "--job", "backtest", "--", "true")
        classes = [re.search(r"--class (\w+)", " ".join(call)).group(1) for call in self.admits()]  # type: ignore[union-attr]
        self.assertEqual(["red", "measure"], classes)

    def test_ungated_the_command_runs_at_once_with_no_ticket(self) -> None:
        cases = [{"KINOWO_GOVERNOR": "0"}, {"KINOWO_JVM_GATE_OS": "Linux"},
                 {"KINOWO_GOVERNOR_BIN": self.path("no-agentctl")}, {"KINOWO_GOV_CPU_HELD": "1"}]
        for env in cases:
            done = self.governed("--job", "j", "--", sys.executable, self.probe, **env)
            self.assertEqual(("none\n", 0), (done.stdout, done.code), (env, done.output))
        self.assertEqual([], self.admits())

    def test_a_governor_that_fails_is_warned_about_and_the_command_runs_all_the_same(self) -> None:
        done = self.governed("--job", "j", "--", "echo", "ran", GOV_REFUSE="1")
        self.assertEqual((0, "ran\n"), (done.code, done.stdout))
        self.assertIn("failed: running without a ticket", done.stderr)

    def test_usage_no_job_or_no_command_is_64(self) -> None:
        self.assertEqual(64, self.run_tool("--", "true").code)
        self.assertEqual(64, self.run_tool("--job", "j").code)

    def test_a_tickets_measured_cpu_is_recorded_for_its_job_with_the_tree_meter(self) -> None:
        done = self.governed("--job", "script-tests", "--cores", "1", "--", sys.executable, "-c", BURN,
                             KINOWO_CPU_METER_POLL="0.2")
        self.assertEqual(5, done.code, done.output)
        usages = self.usages()
        self.assertEqual(1, len(usages))
        usage = usages[0]
        self.assertEqual(("script-tests", "tree"), (usage[usage.index("--job") + 1], usage[usage.index("--meter") + 1]))
        cpu, wall = cli_harness.usage_seconds(usage)
        self.assertGreaterEqual(cpu, 2, f"cpu={cpu} wall={wall}")

    def test_a_command_riding_its_parents_ticket_records_nothing_only_the_holder_reports(self) -> None:
        self.governed("--job", "outer", "--", self.TOOL, "--job", "inner", "--", "true")
        self.assertEqual(["outer"], [usage[usage.index("--job") + 1] for usage in self.usages()])


if __name__ == "__main__":
    unittest.main()
