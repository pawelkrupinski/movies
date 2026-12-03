#!/usr/bin/env python3
"""mixed_keeps.py's tests: a kept mixed row still in the measure passes; a keep of a row no longer mixed is stale; a row's
date, specific `thin dispatch:` why and shape are linted; a keep added needs the `Design:` trailer."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

TOOL = os.path.join(HERE, "mixed_keeps.py")
KEEPS = "test/resources/scala-mixed-keeps.tsv"
METHOD = "worker/a/B.scala:B.run"
WHY = "thin dispatch: it only dispatches on the store's answer, whose read heads the branch"


def rows(*extra: str) -> str:
    return "\n".join(["# the measure's rows", "limit\tcognitive\t15", *extra]) + "\n"


class MixedKeepsTest(ScratchRepositoryCase):
    def setUp(self) -> None:
        super().setUp()
        self.base = self.commit({KEEPS: "# no keeps\n"}, "base")

    def check(self, current: str, rng: str = "") -> "tuple[int, str]":
        path = os.path.join(self.dir.name, "current.tsv")
        with open(path, "w") as f:
            f.write(current)
        done = self.run_python(TOOL, "check", "--current", path, *(["--range", rng] if rng else []))
        return done.returncode, done.stdout + done.stderr

    def keep(self, added: str = "2026-12-03", why: str = WHY, message: str = "keep\n\nDesign: thin dispatch") -> str:
        return self.commit({KEEPS: f"# keeps\nkeep\t{METHOD}\t{added}\t{why}\n"}, message)

    def fails(self, current: str, *said: str) -> None:
        rc, out = self.check(current)
        self.assertEqual(1, rc, out)
        for s in said:
            self.assertIn(s, out)

    def test_a_keep_of_a_standing_mixed_row_passes(self) -> None:
        self.keep()
        rc, out = self.check(rows(f"mixed\t{METHOD}\t4"))
        self.assertEqual(0, rc, out)
        self.assertIn("mixed keeps: 1 kept", out)

    def test_a_keep_of_a_row_no_longer_mixed_is_stale(self) -> None:
        self.keep()
        self.fails(rows(), f"keep {METHOD}: within its rule now (or gone): strike its row")

    def test_a_keep_without_a_date_a_specific_why_or_the_thin_dispatch_lead_fails(self) -> None:
        self.keep(added="today")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "is no YYYY-MM-DD date")
        self.keep(why="thin dispatch: is needed")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "generic")
        self.keep(why="it dispatches on the store's answer, whose read heads the branch of the method")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "thin dispatch: <why>")

    def test_a_keep_added_needs_the_design_trailer(self) -> None:
        base = self.base
        head = self.keep(message="keep\n\nComplexity: not this one")
        rc, out = self.check(rows(f"mixed\t{METHOD}\t4"), f"{base}..{head}")
        self.assertEqual(1, rc, out)
        self.assertIn("Design:", out)
        base = self.commit({KEEPS: "# none\n"}, "strike")
        head = self.keep(message="keep again\n\nDesign: kept as thin dispatch")
        self.assertEqual(0, self.check(rows(f"mixed\t{METHOD}\t4"), f"{base}..{head}")[0])


if __name__ == "__main__":
    unittest.main()
