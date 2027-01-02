#!/usr/bin/env python3
"""No network for the tests: run a command that may reach loopback and nothing else. Order independence's test steps run
through it once their dependencies are fetched (each leg's warm step, the one that may use the network, retrying at
the fetch layer only): a test that still reads the network then fails at once, naming the address, instead of
passing or failing by the day's network (a Maven 429 mid-run, run #53).

  scripts/ci/no-network -- <command...>    run it cut off
  scripts/ci/no-network --probe            the mode this runner allows, one word and why

Modes, the strongest the runner allows (NO_NETWORK_MODE forces one; a mode the runner cannot give is an error):
  netns    Linux: a network namespace holding only loopback, as the same user (unshare --user --map-current-user
           --net; on a github-hosted VM, AppArmor's unprivileged-userns restriction lifted first). Nothing leaves: a
           connect is "Network is unreachable".
  sandbox  macOS: sandbox-exec denying every outbound IP connection but localhost's (EPERM at connect).
  proxy    neither: every HTTP(S) client -- curl, python, every JVM through JAVA_TOOL_OPTIONS -- sent to a closed
           loopback port, loopback exempt. It does not stop a raw socket: a warning says so.
Tested by no_network_test.py beside it; the name callers use is scripts/ci/no-network, a thin exec of this."""
from __future__ import annotations

import platform
import sys
from typing import Callable, Dict, List, Mapping, NoReturn, Optional, Tuple
import ci_machine  # noqa: E402

SANDBOX_PROFILE = ('(version 1)(allow default)(deny network-outbound (remote ip "*:*"))'
                   '(allow network-outbound (remote ip "localhost:*"))')
CLOSED = "127.0.0.1:9"  # discard: nothing listens there
# THE SAME USER INSIDE (Order independence #113, run 45030284135): mapped to root, the JVM's user.home is passwd's
# /root, not $HOME -- every sbt launcher failed "AccessDeniedException: /root/.sbt/..." on ci-runner's job image, whose
# job user is no root. --map-current-user keeps the uid (and so its home and caches); --keep-caps keeps the namespace's
# own capabilities across the exec, which bringing loopback up needs. THE COMMAND HOLDS NONE OF THEM (Order independence
# run 53254120253): kept, CAP_DAC_OVERRIDE let a test read a directory its user had locked (PosterEgressSpec), so the
# shell drops every capability (setpriv) before it execs the command, as the same user with no more rights than outside.
NETNS = ["unshare", "--user", "--map-current-user", "--keep-caps", "--net", "--"]
LOOPBACK_UP = "ip link set lo up 2> /dev/null || ifconfig lo up 2> /dev/null"
DROP_CAPS = "setpriv --inh-caps=-all --ambient-caps=-all --"
USAGE = "usage: no-network -- <command...> | --probe"
PROBES = {
    "netns": "netns (a network namespace with loopback only)",
    "sandbox": "sandbox (sandbox-exec: no outbound IP but localhost)",
    "proxy": "proxy (no network namespace here: HTTP(S) clients sent to a closed port; raw sockets not stopped)",
}


class ModeError(Exception):
    def __init__(self, message: str, code: int) -> None:
        super().__init__(message)
        self.code = code


def quiet(argv: List[str]) -> bool:
    try:
        return ci_machine.run(argv, stdout=ci_machine.DEVNULL, stderr=ci_machine.DEVNULL).returncode == 0
    except OSError:
        return False


def netns_works() -> bool:
    return quiet([*NETNS, "sh", "-c", f"{{ {LOOPBACK_UP}; }} && {DROP_CAPS} true"])


def lift_userns_restriction() -> bool:
    return quiet(["sudo", "-n", "sysctl", "-qw", "kernel.apparmor_restrict_unprivileged_userns=0"])


def netns_allowed(github_hosted_linux: bool, works: Callable[[], bool], lift: Callable[[], bool]) -> bool:
    """Whether a network namespace can be had: it works, or -- GitHub's Ubuntu VMs restrict unprivileged user namespaces
    (AppArmor); the VM is the job's alone, so lift it there -- it works once lifted."""
    return works() or (github_hosted_linux and lift() and works())


def on_github_hosted_linux(env: Mapping[str, str], system: str) -> bool:
    return env.get("RUNNER_ENVIRONMENT") == "github-hosted" and system == "Linux"


def sandbox_works() -> bool:
    return platform.system() == "Darwin" and quiet(["sandbox-exec", "-p", SANDBOX_PROFILE, "true"])


def mode() -> str:
    env = ci_machine.environment()
    hosted = on_github_hosted_linux(env, platform.system())
    return mode_for(env.get("NO_NETWORK_MODE", ""), lambda: netns_allowed(hosted, netns_works, lift_userns_restriction),
                    sandbox_works)


def mode_for(forced: str, netns_ok: Callable[[], bool], sandbox_ok: Callable[[], bool]) -> str:
    """The mode `forced` (NO_NETWORK_MODE) names or, unforced, the first the runner allows; each probe runs only when
    its answer is needed, in this order."""
    if forced == "netns" and not netns_ok():
        raise ModeError("no-network: NO_NETWORK_MODE=netns, but this runner allows no network namespace", 1)
    if forced == "sandbox" and not sandbox_ok():
        raise ModeError("no-network: NO_NETWORK_MODE=sandbox, but this is no macOS with sandbox-exec", 1)
    if forced in ("netns", "sandbox", "proxy"):
        return forced
    if forced:
        raise ModeError(f"no-network: unknown NO_NETWORK_MODE {forced}", 64)
    return "netns" if netns_ok() else "sandbox" if sandbox_ok() else "proxy"


def proxied_environment(env: Mapping[str, str]) -> Dict[str, str]:
    """The variables that send HTTP(S) clients to a closed port, over `env`'s JAVA_TOOL_OPTIONS."""
    out = {name: f"http://{CLOSED}" for name in ("http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY")}
    out["no_proxy"] = out["NO_PROXY"] = "localhost,127.0.0.1,::1"
    java = env.get("JAVA_TOOL_OPTIONS", "")
    out["JAVA_TOOL_OPTIONS"] = (f"{java} " if java else "") + (
        "-Dhttp.proxyHost=127.0.0.1 -Dhttp.proxyPort=9 -Dhttps.proxyHost=127.0.0.1 -Dhttps.proxyPort=9 "
        "-Dhttp.nonProxyHosts=localhost|127.*|[::1]")
    return out


def exec_proxied(command: List[str]) -> NoReturn:
    print("::warning title=no-network::this runner allows no network namespace: HTTP(S) clients go to a closed port, "
          "raw sockets are not stopped", file=sys.stderr, flush=True)
    env = ci_machine.environment()
    env.update(proxied_environment(env))
    exec_command(command)


def exec_failure(program: str, error: OSError) -> Tuple[str, int]:
    """What exec's failure says and exits with: 127 for a command not found, 126 for any other."""
    if isinstance(error, FileNotFoundError):
        return f"no-network: {program}: command not found", 127
    return f"no-network: {program}: {error.strerror}", 126


def exec_command(argv: List[str]) -> NoReturn:
    try:
        ci_machine.replace_process(argv, ci_machine.environment())
    except OSError as error:
        message, code = exec_failure(argv[0], error)
        print(message, file=sys.stderr)
        sys.exit(code)


def launch_argv(chosen: str, command: List[str]) -> Optional[List[str]]:
    """The command wrapped for the chosen mode; None for the proxy, which wraps nothing (it sets the environment)."""
    if chosen == "netns":
        return [*NETNS, "sh", "-c", f'{{ {LOOPBACK_UP}; }} || exit 70; exec {DROP_CAPS} "$@"', "no-network", *command]
    return ["sandbox-exec", "-p", SANDBOX_PROFILE, *command] if chosen == "sandbox" else None


def run(command: List[str]) -> NoReturn:
    argv = launch_argv(mode(), command)
    if argv:
        exec_command(argv)
    exec_proxied(command)


def main(argv: Optional[List[str]] = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    try:
        if args[:1] == ["--probe"]:
            print(PROBES[mode()])
            return 0
        if args[:1] == ["--"]:
            if len(args) < 2:
                print("usage: no-network -- <command...>", file=sys.stderr)
                return 64
            run(args[1:])
        print(USAGE, file=sys.stderr)
        return 64
    except ModeError as error:
        print(error, file=sys.stderr)
        return error.code


if __name__ == "__main__":
    sys.exit(main())
