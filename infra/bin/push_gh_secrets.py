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
from typing import List, Mapping, NamedTuple, Optional, Sequence, Set

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
import secrets_map  # noqa: E402

MAP = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "k8s-secrets", "github-secrets.map")
USAGE = (__doc__ or "").split("\n\n")[0]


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
    unknown = [a for a in argv if a.startswith("-") and a not in ("--dry-run", "--all")]
    if unknown:
        print(f"unknown option {unknown[0]}", file=sys.stderr)
        return None
    return Options("--dry-run" in argv, "--all" in argv, [a for a in argv if not a.startswith("-")])


def read_rows(text: str) -> List[Row]:
    return [Row(w[0], w[1], w[2]) for w in secrets_map.map_rows(text)]


def push(runner: tool_process.Runner, env: Mapping[str, str], vault: secrets_map.Vault, row: Row) -> int:
    """The value from the vault to `gh secret set` on stdin."""
    value = vault.value("movies", row.vault_key)
    if value is None:
        return 1
    command = tool_process.Command(["gh", "secret", "set", row.name, "-R", row.repo], env, input=value + "\n")
    return runner.capture(command).code


def say(row: Row, what: str) -> None:
    print(f"  {row.repo} {row.name}: {what}")


def push_rows(options: Options, rows: List[Row], present: Set[str], send: "tool_process.Runner",
              env: Mapping[str, str], vault: secrets_map.Vault) -> int:
    for row in rows:
        if not (options.every or row.name in options.names):
            continue
        if row.vault_key not in present:
            say(row, f"vault key {row.vault_key} not set yet -- skipped")
        elif options.dry:
            say(row, f"WOULD push from {row.vault_key}")
        elif (code := push(send, env, vault, row)) != 0:
            return code
        else:
            say(row, f"pushed from {row.vault_key}")
    return 0


def main(argv: Sequence[str], runner: tool_process.Runner, env: Mapping[str, str], rows: List[Row]) -> int:
    options = parse(argv)
    if options is None:
        return 2
    if not (options.every or options.names):
        print(USAGE, file=sys.stderr)
        return 2
    vault = secrets_map.Vault(runner, env)
    if (code := vault.unlock("movies")) != 0:
        return code
    missing = [n for n in options.names if not any(r.name == n for r in rows)]
    if missing:
        print(f"{missing[0]} is not in {MAP}", file=sys.stderr)
        return 2
    return push_rows(options, rows, set(vault.keys("movies")), runner, env, vault)


if __name__ == "__main__":
    environment = machine.environment()
    table = read_rows(tool_files.Files.here().read_text(MAP))
    sys.exit(main(sys.argv[1:], tool_git.shared_runner(), environment, table))
