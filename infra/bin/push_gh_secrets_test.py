#!/usr/bin/env python3
"""infra/bin/push-gh-secrets, black-box (cli_harness): --dry-run against a stub vault, and a real push against a stub
`gh`. The vault and `gh` are fakes on PATH; the real vault and GitHub are never reached. The same cases hold the shell
tool and its Python rewrite. Run: python3 infra/bin/push_gh_secrets_test.py"""
from __future__ import annotations

import os
import re
import sys
import unittest
from typing import List, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                                "scripts", "lib"))
from harness import cli_harness  # noqa: E402

MAP = os.path.join(cli_harness.ROOT, "infra/k8s-secrets/github-secrets.map")
# Every vault key the map names exists, so every row would be pushed; `get` answers a value built from the key.
SECRETS = """
command = argv[0]
if command == "unlock":
    exit(0)
if command == "list":
    for line in open(env["STUB_MAP"]):
        if line.strip() and not line.lstrip().startswith("#"):
            out(line.split()[2])
    exit(0)
if command == "get":
    out("value-of-" + argv[2])
    exit(0)
exit(2)
"""
GH = """
open(env["STUB_STDIN"], "a").write(sys.stdin.read() + "\\n")
"""


def rows() -> List[Tuple[str, str, str]]:
    with open(MAP) as f:
        return [(w[0], w[1], w[2]) for w in (line.split() for line in f if line.strip() and not line.lstrip().startswith("#"))]


class PushGhSecretsTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("infra/bin/push_gh_secrets.py", "infra/bin/push-gh-secrets")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.program("secrets", SECRETS)
        self.fakes.program("gh", "import sys\n" + GH)
        self.stdin = self.path("gh-stdin")

    def push(self, *args: str) -> cli_harness.Done:
        return self.run_tool(*args, env={"STUB_MAP": MAP, "STUB_STDIN": self.stdin})

    def test_all_dry_run_with_no_names_would_push_every_row_and_succeeds(self) -> None:
        done = self.push("--all", "--dry-run")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(len(rows()), len(re.findall("WOULD push", done.stdout)))

    def test_a_named_dry_run_would_push_that_secrets_rows_only(self) -> None:
        name = rows()[0][1]
        done = self.push("--dry-run", name)
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(sum(1 for r in rows() if r[1] == name), done.stdout.count(f"{name}: WOULD push"))
        self.assertEqual(sum(1 for r in rows() if r[1] == name), done.stdout.count("WOULD push"))

    def test_no_names_and_no_all_is_a_usage_error(self) -> None:
        self.assertEqual(2, self.push("--dry-run").code)

    def test_a_name_the_map_lacks_is_refused(self) -> None:
        self.assertEqual(2, self.push("--dry-run", "NOT_A_SECRET").code)

    def test_an_unknown_option_is_a_usage_error(self) -> None:
        self.assertEqual(2, self.push("--bogus").code)

    def test_a_push_hands_the_value_to_gh_on_stdin_never_in_argv(self) -> None:
        repo, name, vkey = rows()[0]
        done = self.push(name)
        self.assertEqual(0, done.code, done.output)
        self.assertIn(f"  {repo} {name}: pushed from {vkey}", done.stdout)
        self.assertIn("secret set " + name + " -R " + repo, " ".join(self.fakes.calls("gh")[0]))
        self.assertEqual("value-of-" + vkey + "\n", self.read("gh-stdin").splitlines()[0] + "\n")
        self.assertFalse(any("value-of" in word for call in self.fakes.calls("gh") for word in call))


if __name__ == "__main__":
    unittest.main()
