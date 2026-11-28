#!/usr/bin/env python3
"""Push the current vault values into the kinowo cluster's Secrets, per infra/k8s-secrets/secrets.map.
The vault (operator's Touch ID `secrets`: namespace `movies`, or the `<namespace>:` a map row
names) is the source of truth; the Secrets are copies. Values travel vault -> stdin -> ssh -> `kubectl patch --patch-file /dev/stdin` on the
k3s server, never through argv or a file. Reloader restarts the pods that use a changed Secret.

  infra/bin/push-k8s-secrets                     # every Secret in the map
  infra/bin/push-k8s-secrets kinowo/web-secrets  # just one
  infra/bin/push-k8s-secrets --dry-run           # say what would change, change nothing

A map row whose vault key does not exist yet is skipped, and so is a key whose value already
matches (compared by sha256 on the server), so re-running is harmless.
Tests: infra/bin/push_k8s_secrets_test.py."""
from __future__ import annotations

import base64
import hashlib
import json
import os
import sys
from dataclasses import dataclass
from typing import Dict, List, Mapping, NamedTuple, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
KUBECONFIG = "export KUBECONFIG=/etc/rancher/k3s/k3s.yaml"
# key -> sha256 of its current value, computed ON THE SERVER so no value crosses back here
READ_REMOTE = ("set -o pipefail; " + KUBECONFIG + "; kubectl -n {ns} get secret {name} -o json | jq -r "
               "'.data | to_entries[] | \"\\(.key) \\(.value)\"' | while read -r k v; do printf '%s %s\\n' \"$k\" "
               "\"$(printf %s \"$v\" | base64 -d | sha256sum | cut -c1-64)\"; done")
PATCH_REMOTE = KUBECONFIG + "; kubectl -n {ns} patch secret {name} --type merge --patch-file /dev/stdin"


class Row(NamedTuple):
    target: str
    key: str
    vault_key: str


def vault_namespace(vault_key: str) -> str:
    """A map row's vault key is `KEY` (namespace `movies`) or `<namespace>:KEY`."""
    return vault_key.split(":", 1)[0] if ":" in vault_key else "movies"


def read_map(text: str) -> List[Row]:
    rows = [line.split() for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]
    return [Row(w[0], w[1], w[2]) for w in rows if len(w) >= 3]


def parse(argv: Sequence[str]) -> Optional[Tuple[bool, str]]:
    """(dry run, the one secret asked for or ""); None when the line is not one this tool takes."""
    dry, only = False, ""
    for arg in argv:
        if arg == "--dry-run":
            dry = True
        elif "/" in arg:
            only = arg
        else:
            return None
    return dry, only


def sha256(text: str) -> str:
    return hashlib.sha256(text.encode()).hexdigest()


class Vault:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
        self.runner, self.env = runner, env

    def call(self, *words: str) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(["secrets", *words], self.env))

    def keys(self, namespaces: Sequence[str]) -> Optional[Set[str]]:
        """`<namespace>:KEY` for every key each namespace holds; None when one cannot be unlocked."""
        held: Set[str] = set()
        for namespace in namespaces:
            if self.call("unlock", namespace).code != 0:
                return None
            held.update(f"{namespace}:{line.split()[0]}" for line in self.call("list", namespace).stdout.splitlines() if line.split())
        return held

    def value(self, vault_key: str) -> Optional[str]:
        got = self.call("get", vault_namespace(vault_key), vault_key.split(":", 1)[-1])
        return got.stdout.rstrip("\n") if got.code == 0 else None


class Cluster:
    """The k3s server over ssh: the hashes of a Secret's values, and a merge patch (on stdin, never in argv)."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], server: str) -> None:
        self.runner, self.env, self.server = runner, env, server

    def ssh(self, remote: str, patch: Optional[str] = None) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(["ssh", "-o", "BatchMode=yes", self.server, remote], self.env,
                                                        input=patch, stderr_through=True))

    def hashes(self, namespace: str, name: str) -> Optional[Dict[str, str]]:
        done = self.ssh(READ_REMOTE.format(ns=namespace, name=name))
        if done.code != 0:
            return None
        return {w[0]: w[1] for w in (line.split() for line in done.stdout.splitlines()) if len(w) >= 2}

    def patch(self, namespace: str, name: str, encoded: Mapping[str, str]) -> int:
        body = json.dumps({"data": dict(encoded)}, separators=(",", ":"))
        return self.ssh(PATCH_REMOTE.format(ns=namespace, name=name), body).code


@dataclass(frozen=True)
class Plan:
    changes: Dict[str, str]  # key -> base64 of its new value
    failed: bool


def plan_secret(target: str, rows: List[Row], held: Set[str], current: Mapping[str, str], vault: Vault) -> Plan:
    changes: Dict[str, str] = {}
    for row in rows:
        if row.target != target:
            continue
        name, vname = vault_namespace(row.vault_key), row.vault_key.split(":", 1)[-1]
        if f"{name}:{vname}" not in held:
            print(f"  {target} {row.key}: vault key {name}:{vname} not set yet -- skipped")
            continue
        value = vault.value(row.vault_key)
        if value is None:
            return Plan({}, True)
        if current.get(row.key) == sha256(value):
            print(f"  {target} {row.key}: up to date")
            continue
        changes[row.key] = base64.b64encode(value.encode()).decode()
    return Plan(changes, False)


def push_one(target: str, rows: List[Row], held: Set[str], dry: bool, vault: Vault, cluster: Cluster) -> int:
    namespace, name = target.rsplit("/", 1)[0], target.rsplit("/", 1)[1]
    current = cluster.hashes(namespace, name)
    if current is None:
        return 1
    plan = plan_secret(target, rows, held, current, vault)
    if plan.failed:
        return 1
    keys = " ".join(plan.changes)
    if not plan.changes:
        print(f"{target}: nothing to change")
    elif dry:
        print(f"{target}: WOULD update {keys}")
    elif (code := cluster.patch(namespace, name, plan.changes)) != 0:
        return code
    else:
        print(f"{target}: updated {keys} (Reloader restarts its pods)")
    return 0


def main(argv: Sequence[str], rows: List[Row], vault: Vault, cluster: Cluster) -> int:
    parsed = parse(argv)
    if parsed is None:
        print("usage: push-k8s-secrets [--dry-run] [namespace/secret]", file=sys.stderr)
        return 2
    dry, only = parsed
    held = vault.keys(sorted({vault_namespace(r.vault_key) for r in rows}))
    if held is None:
        return 1
    for target in sorted({r.target for r in rows}):
        if only and only != target:
            continue
        if (code := push_one(target, rows, held, dry, vault, cluster)) != 0:
            return code
    return 0


if __name__ == "__main__":
    environment = machine.environment()
    with open(environment.get("K8S_SECRETS_MAP") or os.path.join(HERE, "..", "k8s-secrets", "secrets.map")) as handle:
        table = read_map(handle.read())
    shared = tool_git.shared_runner()
    sys.exit(main(sys.argv[1:], table, Vault(shared, environment),
                  Cluster(shared, environment, environment.get("K8S_SERVER_HOST") or "monitoring-1")))
