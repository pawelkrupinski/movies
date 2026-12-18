#!/usr/bin/env python3
"""Offline tests for infra/bin/fleet-ssh's `--ssh-config` writer: re-running replaces its own block in place,
leaves the human's stanzas after it intact, and is idempotent.

    python3 infra/bin/fleet_ssh_test.py
"""
import importlib.machinery
import importlib.util
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, RecordingRunner  # noqa: E402
_loader = importlib.machinery.SourceFileLoader("fleet_ssh", os.path.join(HERE, "fleet-ssh"))
_spec = importlib.util.spec_from_loader("fleet_ssh", _loader)
assert _spec is not None
fleet_ssh = importlib.util.module_from_spec(_spec)
_loader.exec_module(fleet_ssh)


class InstallSshConfig(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.path = "/home/me/.ssh/config"
        self.config = fleet_ssh.SshConfigFile(self.files, self.path)

    def write(self, text: str) -> None:
        self.files.write_text(self.path, text)

    def read(self) -> str:
        return self.files.read_text(self.path)

    def test_rerun_keeps_the_stanza_after_the_block_on_its_own_line(self) -> None:
        block = fleet_ssh.ssh_config({"a": "1.1.1.1"}, "me")
        self.write("Host before\n    User x\n" + block + "Host zed\n    User z\n")
        fleet_ssh.install_ssh_config(block, self.config)
        self.assertIn("# END fleet-ssh\nHost zed\n", self.read())

    def test_rerun_is_idempotent(self) -> None:
        block = fleet_ssh.ssh_config({"a": "1.1.1.1"}, "me")
        self.write("Host before\n" + block + "Host zed\n")
        fleet_ssh.install_ssh_config(block, self.config)
        once = self.read()
        fleet_ssh.install_ssh_config(block, self.config)
        fleet_ssh.install_ssh_config(block, self.config)
        self.assertEqual(once, self.read())
        self.assertEqual(1, once.count(fleet_ssh.SSH_CONFIG_BEGIN))

    def test_new_block_replaces_the_old_one(self) -> None:
        self.write(fleet_ssh.ssh_config({"a": "1.1.1.1"}, "me") + "Host zed\n")
        fleet_ssh.install_ssh_config(fleet_ssh.ssh_config({"b": "2.2.2.2"}, "me"), self.config)
        text = self.read()
        self.assertIn("2.2.2.2", text)
        self.assertNotIn("1.1.1.1", text)
        self.assertTrue(text.endswith("Host zed\n"))


    def test_a_new_config_is_private_and_an_existing_ones_mode_is_kept(self) -> None:
        block = fleet_ssh.ssh_config({"a": "1.1.1.1"}, "me")
        fleet_ssh.install_ssh_config(block, self.config)
        self.assertEqual(0o600, self.files.mode(self.path))
        self.files.replace_text(self.path, "Host x\n", 0o640)
        fleet_ssh.install_ssh_config(block, self.config)
        self.assertEqual(0o640, self.files.mode(self.path))


class WithBlock(unittest.TestCase):
    BLOCK = fleet_ssh.SSH_CONFIG_BEGIN + "\nHost a\n" + fleet_ssh.SSH_CONFIG_END + "\n"

    def test_a_config_without_the_block_gets_it_appended_on_a_line_of_its_own(self) -> None:
        self.assertEqual("Host x" + "\n" + self.BLOCK, fleet_ssh.with_block("Host x", self.BLOCK))
        self.assertEqual(self.BLOCK, fleet_ssh.with_block("", self.BLOCK))

    def test_the_block_a_past_run_wrote_is_replaced_and_nothing_else_moves(self) -> None:
        old = fleet_ssh.SSH_CONFIG_BEGIN + "\nHost old\n" + fleet_ssh.SSH_CONFIG_END + "\n"
        self.assertEqual("Host x\n" + self.BLOCK + "Host z\n", fleet_ssh.with_block("Host x\n" + old + "Host z\n", self.BLOCK))


class InMemoryConfig:
    path = "/home/me/.ssh/config"

    def __init__(self, text: str = "") -> None:
        self.text = text

    def read(self) -> str:
        return self.text

    def write(self, text: str) -> None:
        self.text = text


class FakeFlake:
    def __init__(self, addresses: dict) -> None:
        self.addresses = addresses

    def hosts(self):
        return sorted(self.addresses), None

    def address_of(self, name: str):
        return self.addresses[name], None


class WriteSshConfig(unittest.TestCase):
    def test_every_host_is_written_as_the_login_and_the_humans_lines_stay(self) -> None:
        config = InMemoryConfig("Host mine\n")
        code = fleet_ssh.write_ssh_config(FakeFlake({"a": "1.1.1.1", "b": "2.2.2.2"}), {"SSH_USER": "me"}, config)
        self.assertEqual(0, code)
        self.assertTrue(config.text.startswith("Host mine\n" + fleet_ssh.SSH_CONFIG_BEGIN))
        self.assertIn("Host b\n    HostName 2.2.2.2\n    User me\n", config.text)

    def test_no_login_writes_nothing(self) -> None:
        config = InMemoryConfig("Host mine\n")
        self.assertEqual(2, fleet_ssh.write_ssh_config(FakeFlake({"a": "1.1.1.1"}), {}, config))
        self.assertEqual("Host mine\n", config.text)

    def test_no_address_writes_nothing(self) -> None:
        config = InMemoryConfig()
        self.assertEqual(1, fleet_ssh.write_ssh_config(FakeFlake({"a": ""}), {"USER": "me"}, config))
        self.assertEqual("", config.text)


class SshInto(unittest.TestCase):
    class Flake(FakeFlake):
        def private_address_of(self, name: str):
            return "10.20.0.11", None

    def test_ssh_runs_as_the_login_with_the_remote_command_and_its_status_is_the_answer(self) -> None:
        class Failing(RecordingRunner):
            def ran(self, command: Command) -> int:
                return 255
        runner = Failing()
        code = fleet_ssh.ssh_into(runner, {"SSH_USER": "me"}, self.Flake({}), "monitoring-1", "1.2.3.4", ["uptime"])
        self.assertEqual((255, [["ssh", "me@1.2.3.4", "uptime"]]), (code, [list(c.argv) for c in runner.commands]))

    def test_no_login_means_the_bare_address_and_the_environment_is_passed_on(self) -> None:
        runner = RecordingRunner()
        fleet_ssh.ssh_into(runner, {"A": "1"}, self.Flake({}), "other", "1.2.3.4", [])
        self.assertEqual((["ssh", "1.2.3.4"], {"A": "1"}), (list(runner.commands[0].argv), dict(runner.commands[0].env)))


if __name__ == "__main__":
    unittest.main()
