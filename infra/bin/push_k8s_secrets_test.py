#!/usr/bin/env python3
"""infra/bin/push-k8s-secrets, black-box (cli_harness): against a stub vault and a stub ssh -- which vault namespace
each map row reads, which rows it skips, that the patch reaches the server on stdin with each value base64'd and no
value in any argv, and that an unreadable Secret aborts. Nothing here reaches the real vault or cluster. The same cases
hold the shell tool and its Python rewrite. Run: python3 infra/bin/push_k8s_secrets_test.py"""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Dict

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                                "scripts", "lib"))
from harness import cli_harness  # noqa: E402

# One file per key under <namespace>/; it records each `get` it answers.
SECRETS = """
vault = env["STUB_VAULT"]
command = argv[0]
if command == "unlock":
    exit(0)
if command == "list":
    for name in sorted(os.listdir(os.path.join(vault, argv[1]))):
        out(name)
    exit(0)
if command == "get":
    path = os.path.join(vault, argv[1], argv[2])
    if not os.path.isfile(path):
        err("error: not found")
        exit(1)
    open(os.path.join(vault, "gets"), "a").write(argv[1] + ":" + argv[2] + "\\n")
    sys.stdout.write(open(path).read())
    exit(0)
exit(2)
"""
# Every Secret is empty, so every key the vault holds would change: the remote read runs here against the stub kubectl.
SSH = """
case "$*" in
  *"get secret"*) eval "exec bash -c \\"\\${$#}\\"" ;;
  *"patch secret"*) cat > "$STUB_VAULT/patch" ;;
esac
exit 0
"""
KUBECTL = """
[ -z "${STUB_SSH_FAIL_GET:-}" ] || exit 1
echo '{"data":{}}'
"""
MAP = """# <namespace>/<secret>  <SECRET_KEY>  <VAULT_KEY>
kinowo/worker-secrets   TMDB_API_KEY  TMDB_API_KEY
filmowo/filmowo-secrets TMDB_API_KEY  filmowo:TMDB_API_KEY
filmowo/filmowo-secrets RAPIDAPI_KEY  filmowo:RAPIDAPI_KEY
filmowo/filmowo-secrets TRAKT_KEY     filmowo:TRAKT_KEY
kinowo/worker-secrets   RAPIDAPI_KEY  RAPIDAPI_KEY
"""


class PushK8sSecretsTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("infra/bin/push_k8s_secrets.py", "infra/bin/push-k8s-secrets")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("secrets", SECRETS)
        self.fakes.script("ssh", SSH, shell="/usr/bin/env bash")
        self.fakes.script("kubectl", KUBECTL)
        self.vault = self.path("vault")
        self.write("vault/movies/TMDB_API_KEY", "kinowo-tmdb")
        self.write("vault/filmowo/TMDB_API_KEY", "filmowo-tmdb")
        self.write("vault/filmowo/RAPIDAPI_KEY", "filmowo-only")
        self.map = self.write("secrets.map", MAP)

    def push(self, *args: str, **env: str) -> cli_harness.Done:
        return self.run_tool(*args, env={"STUB_VAULT": self.vault, "K8S_SECRETS_MAP": self.map, **env})

    def gets(self) -> str:
        with open(os.path.join(self.vault, "gets")) as f:
            return " ".join(sorted(f.read().split()))

    def test_a_dry_run_reads_each_namespace_its_rows_name_and_skips_what_the_vault_lacks(self) -> None:
        done = self.push("--dry-run")
        self.assertEqual(0, done.code, done.output)
        lines = done.stdout.splitlines()
        self.assertEqual("filmowo:RAPIDAPI_KEY filmowo:TMDB_API_KEY movies:TMDB_API_KEY", self.gets())
        self.assertIn("filmowo/filmowo-secrets: WOULD update TMDB_API_KEY RAPIDAPI_KEY", lines)
        self.assertIn("  filmowo/filmowo-secrets TRAKT_KEY: vault key filmowo:TRAKT_KEY not set yet -- skipped", lines)
        self.assertIn("  kinowo/worker-secrets RAPIDAPI_KEY: vault key movies:RAPIDAPI_KEY not set yet -- skipped", lines)

    def test_a_push_carries_the_base64_value_one_data_entry_per_changed_key_and_no_value_in_any_argv(self) -> None:
        done = self.push("kinowo/worker-secrets")
        self.assertEqual(0, done.code, done.output)
        with open(os.path.join(self.vault, "patch")) as f:
            patch: Dict[str, object] = json.loads(f.read())
        self.assertEqual({"data": {"TMDB_API_KEY": "a2lub3dvLXRtZGI="}}, patch)
        self.assertIn("kinowo/worker-secrets: updated TMDB_API_KEY (Reloader restarts its pods)", done.stdout)
        for words in self.fakes.calls():
            self.assertFalse(any("kinowo-tmdb" in word or "a2lub3dvLXRtZGI" in word for word in words), words)

    def test_an_unreadable_secret_aborts_without_patching(self) -> None:
        done = self.push("kinowo/worker-secrets", STUB_SSH_FAIL_GET="1")
        self.assertEqual(1, done.code, done.output)
        self.assertFalse(os.path.exists(os.path.join(self.vault, "patch")))

    def test_a_bad_command_line_is_a_usage_error(self) -> None:
        self.assertEqual(2, self.push("--bogus").code)


if __name__ == "__main__":
    unittest.main()
