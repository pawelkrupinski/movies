#!/usr/bin/env python3
"""identity_stamp_carry_proof.stamps_read: what the stamp maker's output makes of a commit's stamps."""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in ("", "ci", "lib")]
import identity_stamp_carry_proof as proof  # noqa: E402

DIGEST = "a" * 64


class StampsReadTest(unittest.TestCase):
    def test_every_stamp_a_digest_is_read_by_name(self) -> None:
        out = "".join(f"{stamp}\t{DIGEST}\n" for stamp in proof.STAMPS)
        self.assertEqual({stamp: DIGEST for stamp in proof.STAMPS}, proof.stamps_read("c" * 40, 0, out, ""))

    def test_a_failed_maker_is_undecidable_with_the_tail_of_its_stderr(self) -> None:
        with self.assertRaisesRegex(proof.Undecidable, r"ccccccccccccc? could not be made \(exit 3\): boom"):
            proof.stamps_read("c" * 40, 3, "", "  boom \n")

    def test_a_stamp_that_is_no_digest_is_named_missing(self) -> None:
        out = "".join(f"{stamp}\t{DIGEST}\n" for stamp in proof.STAMPS[1:]) + f"{proof.STAMPS[0]}\tnot-a-digest\n"
        with self.assertRaisesRegex(proof.Undecidable, f"lack {proof.STAMPS[0]}"):
            proof.stamps_read("c" * 40, 0, out, "")


if __name__ == "__main__":
    unittest.main()
