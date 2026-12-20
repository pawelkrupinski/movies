"""ios-simulators' decisions over fakes: the runner answers `simctl` and `ps`, the files are in memory, no Simulator is
touched. The black-box cases (ios-simulators-test.sh) run the real script through stubs.
Run: python3 scripts/ios_simulators_test.py"""
from __future__ import annotations

import importlib.util
import json
import os
import sys
import unittest
from importlib.machinery import SourceFileLoader
from typing import Any

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "ios-simulators")
loader = SourceFileLoader("ios_simulators", SCRIPT)
spec = importlib.util.spec_from_loader(loader.name, loader)
assert spec is not None
sim: Any = importlib.util.module_from_spec(spec)
loader.exec_module(sim)

SETTINGS = sim.Settings("xcrun", "PS", "TREE", "/ledger", 0.0, "/gov-run", "6")


class Machine(RecordingRunner):
    """xcrun and the process table as a laptop answers them: Simulators by udid -> (name, state), `ps`, `ps` pid/ppid lines."""

    def __init__(self, devices: dict[str, tuple[str, str]], ps: str = "", tree: str = "") -> None:
        super().__init__()
        self.devices, self.ps, self.tree = devices, ps, tree

    def captured(self, command: Command) -> Captured:
        argv = list(command.argv)
        if argv[0] == "xcrun" and argv[2] == "list":
            listed = [{"udid": u, "name": n, "state": s} for u, (n, s) in self.devices.items()]
            return Captured(0, json.dumps({"devices": {"iOS 27": listed}}), "")
        if argv[0] == "xcrun" and argv[2] == "shutdown":
            name, _state = self.devices[argv[3]]
            self.devices[argv[3]] = (name, "Shutdown")
            return Captured(0, "", "")
        return Captured(0, {"PS": self.ps, "TREE": self.tree}[argv[2]], "")

    def states(self) -> dict[str, str]:
        return {u: s for u, (_n, s) in self.devices.items()}


def simulators(machine: Machine, files: Files) -> Any:
    def no_spawn(_argv: Any) -> Any:
        raise AssertionError("these cases start no command")

    return sim.Simulators(machine, files, SETTINGS, {}, no_spawn)


class DecisionsTest(unittest.TestCase):
    def test_etime_is_read_with_its_days_hours_minutes_and_seconds(self) -> None:
        self.assertEqual([5, 65, 3665, 90065], [sim.seconds(t) for t in ("00:05", "01:05", "01:01:05", "1-01:01:05")])

    def test_destination_naming_a_booted_device_points_at_its_udid_and_others_are_left(self) -> None:
        command = ["xcodebuild", "-destination", "platform=iOS Simulator,name=iPhone 17,OS=latest"]
        self.assertEqual(["xcodebuild", "-destination", "platform=iOS Simulator,id=U1"], sim.reuse_booted(command, {"U1": "iPhone 17"}))
        self.assertEqual(command, sim.reuse_booted(command, {"U1": "iPhone 16e"}))

    def test_a_process_tree_follows_children_transitively(self) -> None:
        self.assertEqual({1, 2, 3}, sim.tree_of(1, "1 0\n2 1\n3 2\n4 9\n"))


class SimulatorsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.owner = ("iPhone 17", "Booted")

    def test_sweep_shuts_down_only_an_agents_idle_simulator_and_forgets_its_ledger_entry(self) -> None:
        machine = Machine({"OWNER": self.owner, "RED": ("red33-iPhone17", "Booted"), "YOUNG": ("red34-iPhone17", "Booted")},
                          ps="2 05:00:00 /x/Devices/RED/launchd_sim\n3 00:30:00 /x/Devices/YOUNG/launchd_sim\n"
                             "1 3-04:00:00 /x/Devices/OWNER/launchd_sim\n")
        self.files.write_text("/ledger/RED", "1\n")
        sweeper = simulators(machine, self.files)
        sweeper.shut_down(sweeper.due(2))
        self.assertEqual({"OWNER": "Booted", "RED": "Shutdown", "YOUNG": "Booted"}, machine.states())
        self.assertFalse(self.files.exists("/ledger/RED"))

    def test_a_dry_sweep_only_says_what_it_would_shut_down(self) -> None:
        machine = Machine({"RED": ("red33-iPhone17", "Booted")}, ps="2 05:00:00 /x/Devices/RED/launchd_sim\n")
        due = simulators(machine, self.files).due(2)
        self.assertEqual(["ios-simulators: would shut down red33-iPhone17 RED (up 5 h)"], sim.would_shut_down(due))
        self.assertEqual("ios-simulators: 1 agent Simulator(s) to shut down", sim.sweep_summary(len(due), True))
        self.assertEqual({"RED": "Booted"}, machine.states())

    def test_a_simulator_another_runs_test_process_names_is_not_shut_down_after_a_run(self) -> None:
        machine = Machine({"OLD": self.owner, "MINE": ("iPhone 16e", "Booted"), "THEIRS": ("iPhone 16", "Booted")},
                          ps="999 00:10 xcodebuild test -destination platform=iOS Simulator,id=THEIRS\n", tree="5 1\n")
        simulators(machine, self.files).shut_down_new({"OLD"}, 5, "xcodebuild")
        self.assertEqual({"OLD": "Booted", "MINE": "Shutdown", "THEIRS": "Booted"}, machine.states())

    def test_fresh_simulators_are_claimed_in_the_ledger_once(self) -> None:
        machine = Machine({"OLD": self.owner, "NEW": ("iPhone 16e", "Booted")})
        claimed: set[str] = set()
        simulators(machine, self.files).claim_fresh({"OLD"}, 5, claimed)
        self.assertEqual({"NEW"}, claimed)
        self.assertTrue(self.files.exists("/ledger/NEW"))
        self.assertFalse(self.files.exists("/ledger/OLD"))


if __name__ == "__main__":
    unittest.main()
