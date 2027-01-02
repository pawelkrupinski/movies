#!/usr/bin/env python3
"""scripts/ci/no-network, black-box: a command run through it reaches loopback and nothing else -- on macOS by
sandbox-exec, on Linux by a network namespace where the runner allows one, else by proxies to a closed port. The address
it tries is TEST-NET-1 (192.0.2.1, never routed), so the test itself never leaves the machine whatever the mode does.
Ported from no-network-test.sh; the same cases hold the shell tool and its Python rewrite (cli_harness.tool_path)."""
from __future__ import annotations

import os
import platform
import sys
import unittest
from types import SimpleNamespace
from unittest import mock

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402
import no_network  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/no_network.py", "scripts/ci/no-network")

PROBE = """\
import http.server, socket, sys, threading, urllib.request
srv = http.server.HTTPServer(("127.0.0.1", 0), http.server.SimpleHTTPRequestHandler)
threading.Thread(target=srv.serve_forever, daemon=True).start()
print("loopback", urllib.request.urlopen("http://127.0.0.1:%d/" % srv.server_port, timeout=5).status)
try:
    socket.create_connection(("192.0.2.1", 80), timeout=2); print("socket connected")
except socket.timeout:
    print("socket timeout")
except OSError as e:
    print("socket refused", type(e).__name__)
try:
    urllib.request.urlopen("http://192.0.2.1/", timeout=2); print("http fetched")
except Exception as e:
    print("http refused" if "refused" in str(e).lower() or "not permitted" in str(e).lower() or "unreachable" in str(e).lower() else "http " + str(e))
"""
HOME_OF_UID = "import os, pwd; print(pwd.getpwuid(os.getuid()).pw_dir)"


class NoNetworkTest(cli_harness.ToolCase):
    TOOL = TOOL

    def probe_lines(self, *args: str, env=None) -> str:
        self.write("probe.py", PROBE)
        done = self.run_tool(*args, sys.executable, "-I", "-B", self.path("probe.py"), env=env)
        return "|".join(line for line in done.stdout.splitlines() if line.startswith(("loopback", "socket", "http")))

    def mode(self) -> str:
        return self.run_tool("--probe").stdout.split(" ")[0]

    def test_no_command_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.run_tool("--").code)

    def test_an_unknown_mode_is_an_error(self) -> None:
        self.assertEqual(64, self.run_tool("--", "true", env={"NO_NETWORK_MODE": "nope"}).code)

    def test_proxy_mode_keeps_loopback_and_refuses_an_http_client(self) -> None:
        lines = self.probe_lines("--", env={"NO_NETWORK_MODE": "proxy"})
        self.assertEqual("loopback 200|http refused", "|".join(p for p in lines.split("|") if not p.startswith("socket")))

    def test_proxy_mode_sends_every_jvm_to_the_closed_port(self) -> None:
        done = self.run_tool("--", "sh", "-c", 'echo "$JAVA_TOOL_OPTIONS"', env={"NO_NETWORK_MODE": "proxy"})
        self.assertIn("-Dhttps.proxyHost=127.0.0.1 -Dhttps.proxyPort=9 -Dhttp.nonProxyHosts=localhost|127", done.stdout)

    def test_proxy_mode_warns_that_a_raw_socket_is_not_stopped(self) -> None:
        done = self.run_tool("--", "true", env={"NO_NETWORK_MODE": "proxy"})
        self.assertEqual(1, done.stderr.count("::warning title=no-network::"), done.output)

    def test_the_same_uid_and_passwd_home_inside_and_the_tool_home_writable(self) -> None:
        home = self.path("home")
        os.makedirs(home)
        body = ('mkdir -p "$HOME/.sbt/boot" "$HOME/.gradle" && : > "$HOME/.sbt/boot/sbt.boot.lock" && '
                f'echo "$(id -u) $({sys.executable} -I -B -c "{HOME_OF_UID}")"')
        inside = self.run_tool("--", "sh", "-c", body, env={"HOME": home}).stdout.strip()
        import pwd
        self.assertEqual(f"{os.getuid()} {pwd.getpwuid(os.getuid()).pw_dir}", inside)
        self.assertTrue(os.path.isfile(os.path.join(home, ".sbt/boot/sbt.boot.lock")))

    # Order independence #165 (run 53254120253): the namespace's capabilities, kept to bring loopback up, reached the
    # tests too, so a directory the test user had taken every permission from read as any other (CAP_DAC_OVERRIDE), and
    # PosterEgressSpec's "memory cannot be read" case failed there and nowhere else.
    def test_a_command_inside_holds_no_capability_and_cannot_read_a_directory_it_locked(self) -> None:
        locked = self.path("locked")
        os.makedirs(locked)
        os.chmod(locked, 0)
        try:
            done = self.run_tool("--", "sh", "-c", f'ls "{locked}" > /dev/null 2>&1 && echo read || echo denied')
        finally:
            os.chmod(locked, 0o700)
        self.assertEqual("denied", done.stdout.strip(), done.output)

    @unittest.skipUnless(platform.system() == "Darwin", "macOS")
    def test_macos_uses_the_sandbox(self) -> None:
        self.assertEqual("sandbox", self.mode())
        self.assertEqual("loopback 200|socket refused PermissionError|http refused", self.probe_lines("--"))
        self.assertEqual(1, self.run_tool("--", "true", env={"NO_NETWORK_MODE": "netns"}).code)

    @unittest.skipUnless(platform.system() == "Linux", "Linux")
    def test_linux_uses_a_namespace_or_proxies(self) -> None:
        if self.mode() == "netns":
            self.assertEqual("loopback 200|socket refused OSError|http refused", self.probe_lines("--"))
        else:
            self.assertEqual("proxy", self.mode())
        self.assertEqual(1, self.run_tool("--", "true", env={"NO_NETWORK_MODE": "sandbox"}).code)


class QuietThroughTheMachine(unittest.TestCase):
    """A probe's exit status through ci_machine.run: no process of the test's own."""

    def test_a_probe_is_its_exit_status_and_a_missing_command_is_a_no(self) -> None:
        with mock.patch.object(no_network.ci_machine, "run", side_effect=[SimpleNamespace(returncode=0), SimpleNamespace(returncode=1), OSError]):
            self.assertEqual([True, False, False], [no_network.quiet(["probe"]) for _ in range(3)])


class DecisionsOverValues(unittest.TestCase):
    """What the mode and the launch decide, over values handed in: no probe, no process."""

    def test_a_namespace_is_lifted_only_on_github_hosted_linux_and_then_must_work(self) -> None:
        lifted: list = []

        def lift() -> bool:
            lifted.append(1)
            return True
        self.assertTrue(no_network.netns_allowed(False, lambda: True, lift))
        self.assertEqual([], lifted)
        self.assertFalse(no_network.netns_allowed(False, lambda: False, lift))
        self.assertEqual([], lifted)
        answers = iter([False, True])
        self.assertTrue(no_network.netns_allowed(True, lambda: next(answers), lift))
        self.assertEqual([1], lifted)
        self.assertFalse(no_network.netns_allowed(True, lambda: False, lambda: False))

    def test_github_hosted_linux_needs_both(self) -> None:
        self.assertTrue(no_network.on_github_hosted_linux({"RUNNER_ENVIRONMENT": "github-hosted"}, "Linux"))
        self.assertFalse(no_network.on_github_hosted_linux({"RUNNER_ENVIRONMENT": "github-hosted"}, "Darwin"))
        self.assertFalse(no_network.on_github_hosted_linux({}, "Linux"))

    def test_the_launch_wraps_the_command_per_mode_and_the_proxy_wraps_nothing(self) -> None:
        self.assertEqual(["unshare"], no_network.launch_argv("netns", ["x"])[:1])
        self.assertEqual(["sandbox-exec", "-p", no_network.SANDBOX_PROFILE, "x", "y"], no_network.launch_argv("sandbox", ["x", "y"]))
        self.assertIsNone(no_network.launch_argv("proxy", ["x"]))

    def test_the_proxy_environment_keeps_the_javas_own_options(self) -> None:
        env = no_network.proxied_environment({"JAVA_TOOL_OPTIONS": "-Xmx1g"})
        self.assertTrue(env["JAVA_TOOL_OPTIONS"].startswith("-Xmx1g -Dhttp.proxyHost=127.0.0.1"))
        self.assertEqual("http://127.0.0.1:9", env["https_proxy"])
        self.assertEqual(env["no_proxy"], env["NO_PROXY"])
        self.assertTrue(no_network.proxied_environment({})["JAVA_TOOL_OPTIONS"].startswith("-Dhttp.proxyHost"))

    def test_exec_failures_say_126_or_127(self) -> None:
        self.assertEqual(("no-network: x: command not found", 127), no_network.exec_failure("x", FileNotFoundError()))
        self.assertEqual(("no-network: x: Permission denied", 126), no_network.exec_failure("x", PermissionError(13, "Permission denied")))


if __name__ == "__main__":
    unittest.main()
