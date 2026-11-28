#!/usr/bin/env python3
"""Copy vault values (operator's Touch ID `secrets`, namespace `movies`) into GitHub Actions secrets,
per infra/k8s-secrets/github-secrets.map. Values go vault -> stdin -> `gh secret set`, never argv.

  infra/bin/push-gh-secrets NIX_STAGE_SSH_KEY NIX_STAGE_SIGNING_KEY   # just these (normal use)
  infra/bin/push-gh-secrets --all                                     # every mapped key in the vault
  infra/bin/push-gh-secrets --dry-run NAME...                         # say what would be pushed

Name the secrets you rotated: GitHub cannot show a stored value, so there is no way to tell
"already current" and every push overwrites.
Tests: infra/bin/push_gh_secrets_test.py."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass
from typing import List, Mapping, NamedTuple, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
MAP = os.path.join(HERE, "..", "k8s-secrets", "github-secrets.map")
USAGE = __doc__.split("\n\n")[0] if __doc__ else ""


class Row(NamedTuple):
    repo: str
    name: str
    vault_key: str


@dataclass(frozen=True)
class Options:
    dry: bool
    every: bool
    names: List[str]


def parse(argv: Sequence[str]) -> Optional[Options]:
    """The options, or None for an unknown one (said on stderr)."""
    dry, every, names = False, False, []
    for arg in argv:
        if arg == "--dry-run":
            dry = True
        elif arg == "--all":
            every = True
        elif arg.startswith("-"):
            print(f"unknown option {arg}", file=sys.stderr)
            return None
        else:
            names.append(arg)
    return Options(dry, every, names)


def read_map(text: str) -> List[Row]:
    rows = [line.split() for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]
    return [Row(w[0], w[1], w[2]) for w in rows if len(w) >= 3]


class Vault:
    """The vault and GitHub: values go from `secrets get` to `gh secret set` on stdin, never through argv."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
        self.runner, self.env = runner, env

    def unlock(self) -> int:
        # unlock from here: the vault honours it only for this process's children
        return self.runner.capture(tool_process.Command(["secrets", "unlock", "movies"], self.env)).code

    def keys(self) -> List[str]:
        done = self.runner.capture(tool_process.Command(["secrets", "list", "movies"], self.env))
        return [line.split()[0] for line in done.stdout.splitlines() if line.split()]

    def push(self, row: Row) -> int:
        got = self.runner.capture(tool_process.Command(["secrets", "get", "movies", row.vault_key], self.env))
        if got.code != 0:
            return got.code
        value = got.stdout[:-1] if got.stdout.endswith("\n") else got.stdout
        sent = self.runner.capture(tool_process.Command(
            ["gh", "secret", "set", row.name, "-R", row.repo], self.env, input=value + "\n"))
        return sent.code


def main(argv: Sequence[str], vault: Vault, rows: List[Row]) -> int:
    options = parse(argv)
    if options is None:
        return 2
    if not (options.every or options.names):
        print(USAGE, file=sys.stderr)
        return 2
    if (code := vault.unlock()) != 0:
        return code
    present = set(vault.keys())
    for name in options.names:
        if not any(r.name == name for r in rows):
            print(f"{name} is not in {MAP}", file=sys.stderr)
            return 2
    for row in rows:
        if not (options.every or row.name in options.names):
            continue
        if row.vault_key not in present:
            print(f"  {row.repo} {row.name}: vault key {row.vault_key} not set yet -- skipped")
        elif options.dry:
            print(f"  {row.repo} {row.name}: WOULD push from {row.vault_key}")
        elif (code := vault.push(row)) != 0:
            return code
        else:
            print(f"  {row.repo} {row.name}: pushed from {row.vault_key}")
    return 0


if __name__ == "__main__":
    environment = machine.environment()
    with open(MAP) as handle:
        table = read_map(handle.read())
    sys.exit(main(sys.argv[1:], Vault(tool_git.shared_runner(), environment), table))
