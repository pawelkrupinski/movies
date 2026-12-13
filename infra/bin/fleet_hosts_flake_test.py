#!/usr/bin/env python3
"""fleet_hosts.Flake asks nix through the Runner it is given, with the environment it is given, in the flake's directory.

    python3 infra/bin/fleet_hosts_flake_test.py
"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Any, List, Mapping, Tuple
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import fleet_hosts  # noqa: E402
from tool_process import Captured, Command  # noqa: E402


class RecordingRunner:
    """A Runner answering every capture with `captured`, recording the commands."""

    def __init__(self, captured: Captured) -> None:
        self.captured, self.commands = captured, []  # type: Captured, List[Command]

    def capture(self, command: Command) -> Captured:
        self.commands.append(command)
        return self.captured

    def run(self, command: Command) -> int:
        raise AssertionError("the flake only captures")


class FlakeAsksNixThroughItsRunner(unittest.TestCase):
    def ask(self, captured: Captured) -> Tuple[RecordingRunner, Tuple[Any, Any]]:
        runner = RecordingRunner(captured)
        env: Mapping[str, str] = {"PATH": "/p"}
        flake = fleet_hosts.Flake(runner, env, repo="/repo")
        with mock.patch.object(fleet_hosts.nix_path, "put_nix_on_path", return_value="/nix/bin/nix"):
            return runner, flake.address_of("monitoring-1")

    def test_the_address_is_nixs_trimmed_output_asked_in_the_flake_with_the_given_environment(self) -> None:
        runner, answer = self.ask(Captured(0, "128.140.49.167\n", ""))
        self.assertEqual(("128.140.49.167", None), answer)
        command = runner.commands[0]
        self.assertEqual(("/repo", {"PATH": "/p"}), (command.cwd, command.env))
        self.assertEqual(["nix", "eval", "--raw", ".#nixosConfigurations.monitoring-1.config.fleet.publicAddress"],
                         list(command.argv))

    def test_a_failing_nix_is_the_last_line_it_said(self) -> None:
        _, answer = self.ask(Captured(1, "", "warning\nerror: no such attribute\n"))
        self.assertEqual((None, "error: no such attribute"), answer)


if __name__ == "__main__":
    unittest.main()
