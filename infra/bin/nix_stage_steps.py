#!/usr/bin/env python3
"""THE TWO DECISION STEPS OF nix-stage-closures.yml, run from infra/ (the steps' working directory):

  nix_stage_steps.py evaluate   "Every host in the flake evaluates": every host the flake declares instantiated
                                WITHOUT building (`drvPath` forces the whole module system, assertions included, and
                                compiles nothing), each one that does not named; a flake with no host is no pass.
  nix_stage_steps.py stage      "Build, sign, copy and pin -- activating nothing": the keys made files with modes, then
                                bin/stage-nixos-closures, its exit kept and annotated.

THE ROSTER IS THE FLAKE, never a list in this file -- the rule bin/stage-nixos-closures follows and for the same reason:
a hand-kept list of hosts silently stops matching the fleet. THE TOOL IS THE POLICY: which hosts are covered, what
counts as a failure and what an operator is told to run next live in bin/stage-nixos-closures, so the same behaviour is
available from a laptop and this workflow cannot quietly diverge from it.

The steps' inline blocks until 2026-11-22 (the shell-to-Python migration's workflow blocks); nix_stage_steps_test.py
holds both."""
from __future__ import annotations

import json
import os
import sys
from typing import Dict, List, Mapping, NamedTuple, Optional, TextIO, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from cli import tool_actions  # noqa: E402
import tool_process  # noqa: E402

# What `nix copy` passes to its own ssh. It must AGREE with the options bin/stage-nixos-closures uses for its direct
# calls -- otherwise its "is this host already current" probe succeeds under one set of rules and the copy fails under
# another, which reads as an unreachable host that answered a moment ago.
SSH_OPTIONS = "-o BatchMode=yes -o StrictHostKeyChecking=accept-new -o ConnectTimeout=10"
NOT_STAGED = ("bin/stage-nixos-closures exited 2 -- it could not read the flake or found no hosts, which is NOT the same"
              " as every host being up to date.")


def host_names(code: int, stdout: str) -> List[str]:
    """The names `nix eval --json` listed; none when it failed, said something that is no JSON, or listed no array."""
    try:
        names: object = json.loads(stdout) if code == 0 else []
    except ValueError:
        names = []
    return [str(n) for n in cast(List[object], names)] if isinstance(names, list) else []


class Nix:
    """The flake's evaluations, one effect a method: `nix` run in infra/ with the step's environment."""

    def __init__(self, infra: str, env: Mapping[str, str], runner: tool_process.Runner) -> None:
        self.infra, self.env, self.runner = infra, env, runner

    def host_listing(self) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(
            ["nix", "eval", "--json", ".#nixosConfigurations", "--apply", "builtins.attrNames"], self.env, cwd=self.infra))

    def evaluates(self, host: str) -> bool:
        target = f".#nixosConfigurations.{host}.config.system.build.toplevel.drvPath"
        return self.runner.run(tool_process.Command(["nix", "eval", "--raw", target], self.env, cwd=self.infra)) == 0


class Stager:
    """The run of bin/stage-nixos-closures over the keys made files: the disk and the process, one block."""

    def __init__(self, infra: str, runner: tool_process.Runner, files: Files) -> None:
        self.infra, self.runner, self.files = infra, runner, files

    def run(self, workspace_parent: Optional[str], ssh_dir: str, keys: "Keys", env: Mapping[str, str]) -> int:
        # THE SECRETS BECOME FILES, WITH MODES, AND ARE REMOVED ON EVERY EXIT PATH: a private key in a child's
        # environment is visible there, and OpenSSH REFUSES a group- or world-readable one ("Permission denied
        # (publickey)", which looks like the host rejecting it).
        workspace = self.files.new_directory(workspace_parent, "nix-stage.") if workspace_parent \
            else self.files.make_scratch("nix-stage.")  # a new directory is made owner-only (mode 700)
        try:
            signing = self.private_file(os.path.join(workspace, "signing.key"), keys.signing)
            # THE SSH KEY GOES WHERE A PLAIN `ssh` LOOKS FOR IT: `nix copy --to ssh://...` spawns its OWN ssh, so a key
            # named only on the tool's command lines would not be found by the copy -- the one step that matters.
            self.private_file(os.path.join(ssh_dir, "id_ed25519"), keys.ssh)
            staged: Dict[str, str] = dict(env, NIX_SSHOPTS=SSH_OPTIONS, NIX_SIGNING_KEY_FILE=signing)
            return self.runner.run(tool_process.Command(
                [sys.executable, os.path.join(self.infra, "bin/stage-nixos-closures")], staged, cwd=self.infra))
        finally:
            self.files.remove_tree(workspace)

    def private_file(self, path: str, text: str) -> str:
        """`text` and a newline into `path`, readable by its owner alone from the moment it exists."""
        self.files.replace_text(path, text + "\n", 0o600)
        return path


class Keys(NamedTuple):
    signing: str
    ssh: str


class Steps:
    def __init__(self, env: Mapping[str, str], nix: Nix, stager: Stager, actions: tool_actions.Actions,
                 out: TextIO) -> None:
        self.env = env
        self.nix = nix
        self.stager = stager
        self.actions = actions
        self.out = out

    def hosts(self) -> List[str]:
        listed = self.nix.host_listing()
        self.out.write(listed.stderr)
        return host_names(listed.code, listed.stdout)

    def evaluate(self) -> int:
        hosts = self.hosts()
        if not hosts:
            self.actions.annotate("error", "Nothing was evaluated", "This flake declares no nixosConfigurations, which is"
                                  " NOT the same as every host being fine.")
            return 1
        overall = 0
        for host in hosts:
            self.actions.group(host)
            if self.nix.evaluates(host):
                self.actions.say(f"\n  {host}: evaluates")
            else:
                self.actions.annotate("error", "A host does not evaluate", f"{host} -- main will not build for it, so"
                                      " bin/stage-nixos-closures cannot stage it and the host cannot self-heal.")
                overall = 1
            self.actions.end_group()
        return overall

    def missing_key(self) -> bool:
        """EACH PREREQUISITE IS REPORTED AS ITSELF: "there is no signing key" and "a host refused the key" are
        different problems with different owners."""
        if not self.env.get("NIX_STAGE_SIGNING_KEY"):
            self.actions.annotate("error", "No signing key", "secrets.NIX_STAGE_SIGNING_KEY is unset, so closures could"
                                  " not be signed -- and the hosts accept this job's paths ONLY because they are signed,"
                                  " since the deploy account is deliberately not a trusted nix user. Nothing was staged.")
            return True
        if not self.env.get("NIX_STAGE_SSH_KEY"):
            self.actions.annotate("error", "No deploy key", "secrets.NIX_STAGE_SSH_KEY is unset, so no host could be"
                                  " reached. Nothing was staged.")
            return True
        return False

    def stage(self) -> int:
        if self.missing_key():
            return 1
        ssh_dir = os.path.join(self.env.get("HOME") or os.path.expanduser("~"), ".ssh")
        status = self.stager.run(self.env.get("RUNNER_TEMP") or None, ssh_dir,
                                 Keys(self.env["NIX_STAGE_SIGNING_KEY"], self.env["NIX_STAGE_SSH_KEY"]), self.env)
        self.annotate_staging(status)
        return status

    def annotate_staging(self, status: int) -> None:
        if status == 2:
            self.actions.annotate("error", "Nothing was staged", NOT_STAGED)
        elif status != 0:
            self.actions.annotate("error", "A host could not be staged", f"bin/stage-nixos-closures exited {status}. A"
                                  " host that could not be reached has NOT got the closure, and what it would run is"
                                  " unknown. Scroll up for which.")


def main(argv: List[str]) -> int:
    """The composition point: infra/ (this file's parent's), the environment, the real runner and step commands."""
    infra, env, runner, files = os.path.dirname(HERE), machine.environment(), tool_process.SubprocessRunner(), Files.here()
    steps = Steps(env, Nix(infra, env, runner), Stager(infra, runner, files),
                  tool_actions.Actions(env, sys.stdout, files), sys.stdout)
    commands = {"evaluate": steps.evaluate, "stage": steps.stage}
    if len(argv) != 1 or argv[0] not in commands:
        print("usage: nix_stage_steps.py evaluate|stage", file=sys.stderr)
        return 64
    return commands[argv[0]]()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
