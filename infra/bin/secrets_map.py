"""THE VAULT AND ITS MAPS, shared by infra/bin/push-gh-secrets and infra/bin/push-k8s-secrets: a map row is
whitespace-separated words (comments and blank lines aside), and the vault is the operator's Touch ID `secrets`
command, asked through an injected Runner. A value is only ever handed on through a pipe or stdin, never argv.
Tests: push_gh_secrets_test.py, push_k8s_secrets_test.py."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
import tool_process  # noqa: E402


def map_rows(text: str) -> List[List[str]]:
    """The words of each row of a map file of at least three words."""
    rows = [line.split() for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]
    return [words for words in rows if len(words) >= 3]


def key_names(listing: str) -> List[str]:
    """The key of each line of `secrets list`."""
    return [line.split()[0] for line in listing.splitlines() if line.split()]


class Vault:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
        self.runner, self.env = runner, env

    def call(self, *words: str) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(["secrets", *words], self.env))

    def unlock(self, namespace: str) -> int:
        """Unlock from here: the vault honours it only for this process's children."""
        return self.call("unlock", namespace).code

    def keys(self, namespace: str) -> List[str]:
        return key_names(self.call("list", namespace).stdout)

    def value(self, namespace: str, key: str) -> Optional[str]:
        """The value of a key without its trailing newlines (`$(secrets get ...)`); None when the vault refuses."""
        got = self.call("get", namespace, key)
        return got.stdout.rstrip("\n") if got.code == 0 else None
