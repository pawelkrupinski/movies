#!/usr/bin/env python3
"""identity_stamp_carry.py's pure readings: the command line a request is, the first proof that carries, and what is said
when none does."""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in ("", "ci", "lib")]
import identity_stamp_carry as tool  # noqa: E402
from identity_stamp_carry_proof import TABLE  # noqa: E402


class RequestOfTest(unittest.TestCase):
    def test_verify_and_auto_take_their_range_and_auto_its_no_commit_flag(self) -> None:
        self.assertEqual(tool.Request("verify", "a..b"), tool.request_of(["verify", "a..b"]))
        self.assertEqual(tool.Request("auto", "a..b", commit=False), tool.request_of(["auto", "a..b", "--no-commit"]))
        self.assertTrue(tool.request_of(["auto", "a..b"]).commit)

    def test_propose_reads_its_proof_and_table_in_any_order(self) -> None:
        self.assertEqual(tool.Request("propose", "a..b", "what-if", "t.tsv"),
                         tool.request_of(["propose", "a..b", "--table", "t.tsv", "--proof", "what-if"]))
        self.assertEqual(tool.Request("propose", "a..b", None, TABLE), tool.request_of(["propose", "a..b"]))

    def test_propose_names_the_first_argument_it_does_not_know(self) -> None:
        self.assertEqual(tool.Request("bad-option", "a..b", bad_option="--force"),
                         tool.request_of(["propose", "a..b", "--force", "--proof", "x"]))
        self.assertEqual("--proof", tool.request_of(["propose", "a..b", "--proof"]).bad_option)


class FirstProofTest(unittest.TestCase):
    def test_the_first_attempt_that_carries_wins_and_later_ones_are_never_read(self) -> None:
        read = []

        def attempts():
            for kind, carried, why in [("pure-move", set(), ["not pure"]), ("what-if", {"identity-rules"}, []),
                                       ("never", {"x"}, [])]:
                read.append(kind)
                yield kind, carried, why
        self.assertEqual(tool.Proven("what-if", {"identity-rules"}, ["pure-move: not pure"]), tool.first_proof(attempts()))
        self.assertEqual(["pure-move", "what-if"], read)

    def test_no_attempt_carrying_leaves_every_refusal(self) -> None:
        self.assertEqual(tool.Proven("", set(), ["a: x", "a: y", "b: z"]),
                         tool.first_proof([("a", set(), ["x", "y"]), ("b", set(), ["z"])]))

    def test_the_refusal_says_the_range_then_each_reason_indented(self) -> None:
        self.assertEqual(["REFUSED: no proof holds for a..b; its stamps bump, as any unproven change's do", "  a: x"],
                         tool.refusal_lines("a..b", ["a: x"]))


if __name__ == "__main__":
    unittest.main()
