#!/usr/bin/env python3
"""scripts/identity_judge_cards over in-memory files and a scripted PATH search: --out makes its directory through the
Files seam, and the vault fallback looks for `secrets` through the machine's search, never the disk itself."""
from __future__ import annotations

import os
import sys
import unittest
from typing import NoReturn, Optional, Sequence
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import identity_judge_cards  # noqa: E402


class JudgeCardsFiles(unittest.TestCase):
    def test_out_is_made_in_the_files_seam(self) -> None:
        files = Files.in_memory("/work")
        options = identity_judge_cards.Options(files)
        self.assertEqual(1, options.word(["--out", "/work/cards"], 0))
        self.assertEqual("directory", files.disk.kind("/work/cards"))
        self.assertEqual(["--out", "/work/cards"], options.passed)

    def test_the_vault_fallback_searches_the_path_through_the_machine(self) -> None:
        searched: list[tuple[str, Optional[str]]] = []

        def on_path(program: str, path: Optional[str]) -> Optional[str]:
            searched.append((program, path))
            return None

        with mock.patch.object(machine, "on_path", on_path), mock.patch("sys.stderr"):
            self.assertEqual(1, identity_judge_cards.with_vault_key(["--live"], {"PATH": "/p"}, self.refusing_replace))
        self.assertEqual([("secrets", "/p")], searched)

    @staticmethod
    def refusing_replace(argv: Sequence[str]) -> NoReturn:
        raise AssertionError(f"no exec expected: {argv}")

    def test_the_vault_fallback_runs_this_tool_again_under_secrets_through_the_machine(self) -> None:
        class Replaced(Exception):
            pass

        replaced: list[Sequence[str]] = []

        def replace(argv: Sequence[str]) -> NoReturn:
            replaced.append(list(argv))
            raise Replaced()

        with mock.patch.object(machine, "on_path", lambda program, path: "/bin/secrets"), self.assertRaises(Replaced):
            identity_judge_cards.with_vault_key(["--live", "--offline"], {"PATH": "/p"}, replace)
        self.assertEqual([["secrets", "run", "movies", "TMDB_API_KEY", "--",
                           os.path.join(identity_judge_cards.HERE, "identity-judge-cards"), "--live", "--offline"]], replaced)

    def test_only_a_live_read_without_a_tmdb_key_wants_the_vault(self) -> None:
        wants = identity_judge_cards.wants_vault_key
        self.assertEqual([True, False, False, False],
                         [wants(["--live"], {}), wants(["--live"], {"TMDB_API_KEY": "k"}), wants(["--all"], {}),
                          wants([], {"TMDB_API_KEY": "k"})])


if __name__ == "__main__":
    unittest.main()
