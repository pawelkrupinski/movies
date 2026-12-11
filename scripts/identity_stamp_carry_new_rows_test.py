#!/usr/bin/env python3
"""identity_stamp_carry_rows.new_carry_rows: a row for each stamp the range moves, the proof carries and the table lacks."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), d) for d in (".", "lib", "ci")]
import identity_stamp_carry_rows as carry  # noqa: E402

BEFORE = {"identity-rules": "a" * 40, "venue-slot": "b" * 40, "agreement-rules": "c" * 40}
AFTER = {"identity-rules": "d" * 40, "venue-slot": "b" * 40, "agreement-rules": "e" * 40}


class NewCarryRowsTest(unittest.TestCase):
    def rows(self, carried: set[str], held: set[tuple[str, str]]) -> tuple[list[carry.Row], str]:
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            rows = carry.new_carry_rows("what-if", "1" * 40, "2" * 40, carried, BEFORE, AFTER, held)
        return rows, out.getvalue()

    def test_a_moved_carried_stamp_not_yet_held_is_a_row_and_an_unmoved_one_is_not(self) -> None:
        rows, said = self.rows({"identity-rules", "venue-slot", "agreement-rules"}, set())
        self.assertEqual(["identity-rules", "agreement-rules"], [r.stamp for r in rows])
        self.assertIn("venue-slot: unchanged", said)

    def test_a_moved_stamp_the_proof_does_not_carry_bumps_and_a_held_digest_is_not_added_twice(self) -> None:
        rows, said = self.rows({"agreement-rules"}, {("agreement-rules", "e" * 40)})
        self.assertEqual([], rows)
        self.assertIn("identity-rules: a what-if proof does not carry it: it bumps", said)
        self.assertIn("agreement-rules: eeeeeeeeeeee is carried already", said)


if __name__ == "__main__":
    unittest.main()
